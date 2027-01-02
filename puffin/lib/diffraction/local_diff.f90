! ###############################################
! Copyright 2026, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause
! ###############################################

!> @brief
!> PROTOTYPE: z2-local diffraction by overlap-save, plus the smooth damped
!> high-pass filter it needs.
!>
!> The global diffraction step transforms the whole field mesh with FFTW-MPI,
!> which couples every z2 node to every other and costs all-to-all transposes.
!> Here each rank instead transforms only its own z2 slab, extended by a halo
!> of iDiffHalo nodes taken from its neighbours on each side, applies the same
!> transfer function on that shorter z2 grid, and keeps the interior. That is
!> exact if the diffraction kernel in z2 is shorter than the halo, which it is
!> only for a smooth filter (qSmoothFilter): the hard cut has a kernel that
!> falls off as 1/distance. Halo values wrap round the mesh ends, as the
!> global FFT does.
!>
!> With qDiffBlend the hard cut between slabs becomes a cross-fade. Each slab
!> is weighted by w before its FFT and by w again after it, and the overlaps
!> are sent back to their owners and summed:
!>   A' = sum_j w_j F^-1 T F w_j A,  with sum_j w_j**2 = 1 at every node.
!> The weights neither add nor remove energy and |T| <= 1, so the step cannot
!> amplify the field, whatever the halo length. (The hard cut can: the kernel
!> tail lost beyond a short halo makes it slightly amplifying, every step.)
!> w falls from 1 to 0 over the 2*iDiffHalo nodes centred on each cut, so
!> iDiffHalo may be at most half the shortest slab.
!>
!> Either way a slab plus its two halos may be no longer than the mesh (see
!> maxDiffHalo). setupLocalDiff settles the halo at the first step:
!>
!> - iDiffHalo = 0, the default, is automatic: the width the smooth filter's
!>   kernel needs (autoDiffHalo). If that does not fit this decomposition, the
!>   run uses the global transform, which is exact.
!> - iDiffHalo > 0 is used as given. The run stops if it does not fit, and
!>   warns if it is narrower than the automatic width.
!>
!> diffTransfer is shared with the global path, so the global and local runs
!> can be compared like for like.
!>
!> With qAbsorbKz2 the boundary absorber is applied here too, to each kz2 plane
!> of the block between the transverse and the z2 inverse transforms (see
!> absorb_kz2.f90). It sits between the blending weights like the diffraction
!> factor, and cannot increase the field energy either.

module LocalDiff

use puffin_kinds, only: WP, IP
use puffin_mpiInfo, only: tProcInfo_G
use transforms, only: Afftw, tTransInfo_G, pi
use AbsorbKz2, only: initAbsorbKz2, absorbPlane, absorbKEff, smoothStep
use puffin_fftw3, only: fftw_alloc_complex, fftw_plan_dft_3d, fftw_plan_many_dft, &
  fftw_execute_dft, FFTW_FORWARD, FFTW_BACKWARD, FFTW_MEASURE, FFTW_ESTIMATE
use Globals, only: NX_G, NY_G, NZ2_G, sLengthOfElmZ2_G, kx_G, ky_G, fieldMesh, iPeriodic, &
  sfilt, sperwaves_G, iDiffHalo, qDiffBlend, qRadial_G, NR_G, nModes_G, iMaxAzimMode_G, &
  r_f_G, r_c_G, r_dr_G, sRadialDr0_G, iRadialCNSubsteps_G, iRadialDiffMethod_G, &
  qAbsorbKz2, sLengthOfElmX_G, sLengthOfElmY_G, NBX_G, NBY_G, sBeta_G
use RadialGrid, only: buildRadialLaplacian, applyRadialSliceMethod
use mpi, only: MPI_ALLGATHER, MPI_INTEGER, MPI_ISSEND, MPI_RECV, MPI_WAITALL, &
  MPI_DOUBLE_PRECISION, MPI_STATUS_SIZE

use, intrinsic :: iso_c_binding, only: C_DOUBLE_COMPLEX, C_PTR, C_SIZE_T, C_INT, c_f_pointer

implicit none (type, external)
private

public :: diffTransfer, filterCutoff, LocalDiffraction, applySmoothSlice, setupLocalDiff

! Exposed for the unit tests (testLocalDiff.pf): the halo bookkeeping, the
! blend weights and the choice of halo, which are pure and need no MPI or
! field mesh.

public :: tRun, haloRuns, blendWeight, niceLength, maxDiffHalo, autoDiffHalo, &
          dampingEdgeJump, pickDiffHalo, haloTooNarrow

! What pickDiffHalo decides

integer, parameter, public :: iHaloLocal_CG = 1, iHaloGlobal_CG = 2, iHaloReject_CG = 3

! Automatic halo (see autoDiffHalo): its length in widths sigma_z of the smooth
! filter's z2 kernel, its least length in nodes, and the largest damping jump
! at the mesh Nyquist edge (see dampingEdgeJump) for which it holds.

real(kind=wp), parameter, public :: sHaloAlpha_CG = 4.5_wp
integer(kind=ip), parameter, public :: iHaloMin_CG = 20_ip
real(kind=wp), parameter, public :: sMaxEdgeJump_CG = 1.0e-2_wp


!> One contiguous run of z2 slices that one rank sends to another to fill
!> part of the receiver's halo. e0 is its first position in the receiver's
!> extended block, g0 the global z2 index of that slice (both 0-based).
!> id is the run's 1-based place in the receiver's list, and is the MPI tag
!> both ways: unique for each receiver, so for each sender-receiver pair, and
!> small (at most the length of the list) whatever the size of the slab -
!> unlike e0, which could pass MPI_TAG_UB (only 32767 is guaranteed).

type tRun
  integer(kind=ip) :: e0 = 0, g0 = 0, n = 0
  integer :: owner = 0, dest = 0, id = 0
end type tRun

type tBuf
  complex(C_DOUBLE_COMPLEX), allocatable :: a(:,:,:)
end type tBuf

logical, save :: qInit = .false.
integer(kind=ip), save :: nLoc, myStart, nExt, wL, nGlob
integer, allocatable, save :: starts(:), counts(:)   ! first z2 slice and slab size of each rank
type(C_PTR), save :: cbuf, fplanL, bplanL
complex(C_DOUBLE_COMPLEX), pointer, save :: Aext(:,:,:)
real(kind=wp), allocatable, save :: kz2Ext(:), kperp2(:,:)
real(kind=wp), allocatable, save :: rSubL(:,:), rDiagL(:,:), rSupL(:,:)
integer(kind=ip), save :: nT1 = 0_ip, nT2 = 0_ip
type(tRun), allocatable, save :: sends(:), recvs(:), selfs(:)

! Halo send buffers and their requests, one per send run, kept between calls
! (MPI_ISSEND needs a buffer that outlives the call, and the sizes never change).

type(tBuf), allocatable, save :: sbuf(:)
integer, allocatable, save :: sreq(:), sstats(:,:)

! Blended slabs only: the weight at each z2 node of the extended block, and the
! buffers and requests that carry the overlaps back, one per receive run.

real(kind=wp), allocatable, save :: wBlend(:)
type(tBuf), allocatable, save :: rbuf(:)
integer, allocatable, save :: rreq(:), rstats(:,:)

! The smooth filter's diffraction factor depends on x and y only through
! kx**2 + ky**2, so, as in multiplyexp, exp() is evaluated once per pair of
! distinct kx**2, ky**2 values in each slice. ux, uy map each mode to its
! distinct value (exact equality, so the operands are the same as per mode).

logical, save :: qKCache = .false.
integer(kind=ip), allocatable, save :: ux(:), uy(:)
real(kind=wp), allocatable, save :: kx2u(:), ky2u(:)
complex(kind=wp), allocatable, save :: kfac(:,:)

contains


!> Smallest length >= n with no prime factor above 7, so FFTW stays fast.
!> The extra nodes go on the right-hand halo.

pure integer(kind=ip) function niceLength(n)

  integer(kind=ip), intent(in) :: n
  integer(kind=ip) :: m, r

  niceLength = n
  do
    r = niceLength
    do m = 2, 7
      if (m == 4 .or. m == 6) cycle
      do while (mod(r, m) == 0)
        r = r / m
      end do
    end do
    if (r == 1) return
    niceLength = niceLength + 1
  end do

end function niceLength


!> High-pass cutoff in physical kz2, as multiplyexp sets it: sFiltFrac * k_r.
!> Off for a single-slice periodic mesh.

real(kind=wp) function filterCutoff()

  filterCutoff = 2.0_WP*pi*sfilt/(real(nz2_G, kind = wp) * sLengthOfElmZ2_G)
  if ((fieldMesh == iPeriodic) .and. (sperwaves_G <= 1.1_wp) ) filterCutoff = 0.0_wp

end function filterCutoff


!> Diffraction window in |kz2|: an erf step centred on the cutoff, width
!> cutoff/3. Its z2 kernel decays like a Gaussian, so a short halo holds it.
!> (A compact-support C-infinity step was tried first; its kernel decays only
!> like exp(-sqrt(distance)), and that set the halo error.)

elemental real(kind=wp) function smoothWindow(k, cutoff)

  real(kind=wp), intent(in) :: k, cutoff

  if (cutoff <= 0.0_wp) then
    smoothWindow = merge(1.0_wp, 0.0_wp, k > 0.0_wp)
    return
  end if
  smoothWindow = 0.5_wp * (1.0_wp + erf((k - cutoff) / (cutoff / 3.0_wp)))

end function smoothWindow


!> Diffraction transfer function for one Fourier mode over a step h.
!> kz2p is the mode's physical z2 wavenumber, kGrid its stored one (they
!> differ only in averaged mode) and kNyq the z2 Nyquist wavenumber.
!>
!> Hard filter (qSmooth false): exactly multiplyexp's rule - diffract above
!> the cutoff, and below it zero the mode (qFilt) or leave it alone.
!>
!> Smooth filter:
!>   T = [1 + (exp(i phi) - 1) S U] * exp(-h rate G)
!> - S, the erf window, fades diffraction in across the cutoff.
!> - U fades it out again from 0.8 to 1.0 of the z2 Nyquist wavenumber. phi
!>   is odd in kz2, so without U the transfer function jumps across +-Nyquist
!>   and its z2 kernel falls off only as 1/distance. Nothing physical lives
!>   there (2 nodes per wavelength).
!> - With qFilt the low band is damped at `rate` per unit zbar, shaped by the
!>   Gaussian G = exp(-k^2 / (2 (0.35 cutoff)^2)), so that n steps of h/n remove
!>   exactly what one step of h does and the damping kernel is short too.

elemental complex(kind=wp) function diffTransfer(h, kp2, kz2p, kGrid, kNyq, cutoff, qSmooth, &
                                                 qFilt, rate) result(T)

  real(kind=wp), intent(in) :: h, kp2, kz2p, kGrid, kNyq, cutoff, rate
  logical, intent(in) :: qSmooth, qFilt
  real(kind=wp) :: S, U

  if (.not. qSmooth) then
    if ((kz2p > cutoff) .or. (kz2p < -cutoff)) then
      if (kz2p /= 0.0_wp) then
        T = exp(cmplx(0.0_wp, h * kp2 / (2.0_wp * kz2p), kind=wp))
      else
        T = (1.0_wp, 0.0_wp)
      end if
    else
      T = merge((0.0_wp, 0.0_wp), (1.0_wp, 0.0_wp), qFilt)
    end if
  else
    S = smoothWindow(abs(kz2p), cutoff)
    U = 1.0_wp - smoothStep((abs(kGrid) - 0.8_wp * kNyq) / (0.2_wp * kNyq))
    T = (1.0_wp, 0.0_wp)
    if (kz2p /= 0.0_wp) T = T + (exp(cmplx(0.0_wp, h * kp2 / (2.0_wp * kz2p), kind=wp)) &
                                 - 1.0_wp) * S * U
    if (qFilt .and. cutoff > 0.0_wp) then
      T = T * exp(-h * rate * exp(-0.5_wp * (kz2p / (0.35_wp * cutoff))**2))
    end if
  end if

end function diffTransfer


!> Smooth-filter step for one z2 slice of the transformed field. Same result
!> as diffTransfer with qSmooth, but the window, taper and damping depend only
!> on kz2, so they are evaluated once per slice rather than per mode, and the
!> complex exponential is skipped where the window is negligible.

subroutine applySmoothSlice(slab, h, kz2p, kGrid, kNyq, cutoff, qFilt, rate)

  complex(C_DOUBLE_COMPLEX), intent(inout) :: slab(:,:)
  real(kind=wp), intent(in) :: h, kz2p, kGrid, kNyq, cutoff, rate
  logical, intent(in) :: qFilt
  real(kind=wp) :: SU, D
  integer(kind=ip) :: ia, ib, ix, iy

  SU = smoothWindow(abs(kz2p), cutoff) * &
       (1.0_wp - smoothStep((abs(kGrid) - 0.8_wp * kNyq) / (0.2_wp * kNyq)))
  D = 1.0_wp
  if (qFilt .and. cutoff > 0.0_wp) then
    D = exp(-h * rate * exp(-0.5_wp * (kz2p / (0.35_wp * cutoff))**2))
  end if

  if (SU > 1.0e-14_wp .and. kz2p /= 0.0_wp) then
    if (.not. qKCache) call initKCache()
    do ib = 1, size(kfac, 2)
      do ia = 1, size(kfac, 1)
        kfac(ia, ib) = D * (1.0_wp + (exp(cmplx(0.0_wp, h * (kx2u(ia) + ky2u(ib)) / &
                                                (2.0_wp * kz2p), kind=wp)) - 1.0_wp) * SU)
      end do
    end do
    do iy = 1, NY_G
      do ix = 1, NX_G
        slab(ix, iy) = slab(ix, iy) * kfac(ux(ix), uy(iy))
      end do
    end do
  else if (D /= 1.0_wp) then
    slab = slab * D
  end if

end subroutine applySmoothSlice


!> Distinct values of kx**2 and ky**2 and each mode's index into them.

subroutine initKCache()

  call distinctMap(kx_G(0:NX_G-1)**2, ux, kx2u)
  call distinctMap(ky_G(0:NY_G-1)**2, uy, ky2u)
  allocate(kfac(size(kx2u), size(ky2u)))
  qKCache = .true.

end subroutine initKCache


!> u = the distinct values of v (exact equality), map(i) = index of v(i) in u.
!> 1-based map, for an array v passed 1-based.

subroutine distinctMap(v, map, u)

  real(kind=wp), intent(in) :: v(:)
  integer(kind=ip), allocatable, intent(out) :: map(:)
  real(kind=wp), allocatable, intent(out) :: u(:)
  real(kind=wp) :: tmp(size(v))
  integer(kind=ip) :: i, j, n

  allocate(map(size(v)))
  n = 0
  do i = 1, size(v)
    map(i) = 0
    do j = 1, n
      if (tmp(j) == v(i)) then
        map(i) = j
        exit
      end if
    end do
    if (map(i) == 0) then
      n = n + 1
      tmp(n) = v(i)
      map(i) = n
    end if
  end do
  u = tmp(1:n)

end subroutine distinctMap


!> Rank that owns global z2 slice g, or -1.

pure integer function ownerOf(g, starts, counts)

  integer(kind=ip), intent(in) :: g
  integer, intent(in) :: starts(0:), counts(0:)
  integer :: r

  ownerOf = -1
  do r = 0, size(starts) - 1
    if (counts(r) > 0 .and. g >= starts(r) .and. g < starts(r) + counts(r)) then
      ownerOf = r
      return
    end if
  end do

end function ownerOf


!> Halo runs of receiver p: walk its halo positions, starting a new run
!> wherever the owner changes or the global index jumps (the wrap). w is the
!> halo width and nG the number of distinct z2 nodes the halo wraps round.

pure subroutine haloRuns(p, starts, counts, w, nG, runs)

  integer, intent(in) :: p, starts(0:), counts(0:)
  integer(kind=ip), intent(in) :: w, nG
  type(tRun), allocatable, intent(out) :: runs(:)

  type(tRun), allocatable :: tmp(:)
  integer(kind=ip) :: e, g, ne, nr
  integer :: o
  logical :: halo, extend

  allocate(runs(0))
  if (counts(p) == 0) return
  ne = niceLength(int(counts(p), ip) + 2_ip * w)

! Each halo position either extends the run before it or starts a new one, so
! there are never more runs than positions in the block: tmp cannot overflow.

  allocate(tmp(ne))
  nr = 0
  do e = 0, ne - 1
    halo = (e < w) .or. (e >= w + counts(p))
    if (.not. halo) cycle
    g = modulo(int(starts(p), ip) - w + e, nG)
    o = ownerOf(g, starts, counts)
    extend = .false.
    if (nr > 0) extend = (tmp(nr)%owner == o) .and. (tmp(nr)%e0 + tmp(nr)%n == e) &
                         .and. (tmp(nr)%g0 + tmp(nr)%n == g)
    if (extend) then
      tmp(nr)%n = tmp(nr)%n + 1
    else
      nr = nr + 1
      tmp(nr) = tRun(e0=e, g0=g, n=1, owner=o, dest=p, id=int(nr))
    end if
  end do
  runs = tmp(1:nr)

end subroutine haloRuns


!> Widest halo iDiffHalo may be for this z2 decomposition: slab sizes counts
!> (zeros allowed), nG distinct z2 nodes, slabs blended (qBlend) or cut.
!>
!> - Every slab plus its two halos must fit in the mesh: 2w <= nG - (largest
!>   slab). At equality the block is exactly one mesh period and the local
!>   transform is a cyclic shift of the global one; beyond it the block holds
!>   some nodes twice and costs more than the global transform it replaces.
!> - Blended slabs also need 2w <= the shortest slab, so that a slab's two
!>   fades do not overlap and sum w**2 = 1 holds at every node.
!>
!> Depends on the rank count, since the slab sizes do.

pure integer(kind=ip) function maxDiffHalo(counts, nG, qBlend)

  integer, intent(in) :: counts(0:)
  integer(kind=ip), intent(in) :: nG
  logical, intent(in) :: qBlend

  maxDiffHalo = (nG - int(maxval(counts), ip)) / 2_ip
  if (qBlend) maxDiffHalo = min(maxDiffHalo, int(minval(counts, mask=counts > 0), ip) / 2_ip)

end function maxDiffHalo


!> Halo width, in z2 nodes, that the smooth filter's kernel needs: the
!> automatic iDiffHalo, and the width below which an explicit one is warned of.
!>
!> The filter's window is an erf step of width cutoff/3 (smoothWindow), so its
!> z2 kernel has a Gaussian envelope of width
!>   sigma_z = 3 sqrt(2) / cutoff = 3 sqrt(2) / (2 pi sFiltFrac) lambda_r,
!> 2.25 lambda_r at sFiltFrac = 0.3. The halo is sHaloAlpha_CG = 4.5 of those,
!> and at least iHaloMin_CG = 20 nodes: the taper below the z2 Nyquist
!> wavenumber has a kernel of a fixed number of nodes, which is the longer of
!> the two on averaged mode's coarse envelope mesh (lambdarPerCell ~ 1, where
!> sigma_z is only ~2 nodes). An unaveraged mesh is too fine for that floor to
!> matter at the usual sFiltFrac.
!>
!> Both constants are calibrated against global diffraction with the same
!> filter (UKFELs/Puffin#168), for a relative error of ~1e-5 in the resonant
!> band with slabs cut hard. The error grows in proportion to the distance
!> propagated. With qDiffBlend it falls only as a power of the halo, not like
!> a Gaussian, and is ~1e-5 to 1e-4 at this width.
!> @param[in] cutoff Filter cutoff in physical kz2, > 0 (filterCutoff)
!> @param[in] dz2 z2 node spacing

pure integer(kind=ip) function autoDiffHalo(cutoff, dz2)

  real(kind=wp), intent(in) :: cutoff, dz2
  real(kind=wp) :: nodes

  nodes = sHaloAlpha_CG * 3.0_wp * sqrt(2.0_wp) / (cutoff * dz2)

! A vanishing cutoff asks for more nodes than an integer holds. Any mesh is
! shorter than huge/4, and callers can still double this.

  nodes = min(nodes, 0.25_wp * real(huge(1_ip), kind=wp))
  autoDiffHalo = max(iHaloMin_CG, ceiling(nodes, kind=ip))

end function autoDiffHalo


!> How far the smooth filter's low-band damping, in e-folds per period, jumps
!> between the two ends of the z2 mesh's band, kz2 = +-kNyq, which are
!> neighbours in the discrete spectrum. Where it does, the z2 kernel falls off
!> only as 1/distance and no halo holds it.
!>
!> It is zero unaveraged (kz2Carrier = 0), as the damping is even in kz2. An
!> averaged band is centred on its carrier instead, and one edge of it can fall
!> in the damped low band: for the fundamental at sFiltFrac = 0.3, where
!> lambdarPerCell is about 0.36 to 0.8.
!> @param[in] kz2Carrier Carrier wavenumber of the band (0 unaveraged)
!> @param[in] kNyq z2 Nyquist wavenumber
!> @param[in] cutoff Filter cutoff in physical kz2, > 0
!> @param[in] damp Damping at kz2 = 0, in e-folds per period (sFiltDamp)

elemental real(kind=wp) function dampingEdgeJump(kz2Carrier, kNyq, cutoff, damp)

  real(kind=wp), intent(in) :: kz2Carrier, kNyq, cutoff, damp

  dampingEdgeJump = abs(damp * (exp(-0.5_wp * ((kz2Carrier + kNyq) / (0.35_wp * cutoff))**2) - &
                                exp(-0.5_wp * ((kz2Carrier - kNyq) / (0.35_wp * cutoff))**2)))

end function dampingEdgeJump


!> Settle the halo width: what iDiffHalo asks for against what fits.
!> @param[in] iHalo iDiffHalo from the input: > 0 explicit, 0 automatic
!> @param[in] wAuto Width the kernel needs (autoDiffHalo)
!> @param[in] qShort The kernel is short enough for some halo to hold it
!> @param[in] wMax Widest halo this decomposition takes (maxDiffHalo)
!> @param[out] w Halo to use; for iHaloReject_CG, the one refused
!> @param[out] iChoice iHaloLocal_CG: z2-local diffraction with halo w.
!> iHaloGlobal_CG: automatic, and no halo that fits is wide enough, so diffract
!> globally. iHaloReject_CG: explicit, and too wide; stop the run.

pure subroutine pickDiffHalo(iHalo, wAuto, qShort, wMax, w, iChoice)

  integer(kind=ip), intent(in) :: iHalo, wAuto, wMax
  logical, intent(in) :: qShort
  integer(kind=ip), intent(out) :: w
  integer, intent(out) :: iChoice

  if (iHalo == 0_ip) then
    w = wAuto
    iChoice = merge(iHaloLocal_CG, iHaloGlobal_CG, qShort .and. (w <= wMax))
  else
    w = iHalo
    iChoice = merge(iHaloLocal_CG, iHaloReject_CG, w <= wMax)
  end if

end subroutine pickDiffHalo


!> True if an explicit iDiffHalo is narrower than the smooth filter's kernel
!> needs. With the hard filter no width is enough, and reportDiffFlags says so.
!> @param[in] iHalo iDiffHalo from the input: > 0 explicit, 0 automatic
!> @param[in] wAuto Width the kernel needs (autoDiffHalo)
!> @param[in] qSmooth Smooth filter on

pure logical function haloTooNarrow(iHalo, wAuto, qSmooth)

  integer(kind=ip), intent(in) :: iHalo, wAuto
  logical, intent(in) :: qSmooth

  haloTooNarrow = qSmooth .and. (iHalo > 0_ip) .and. (iHalo < wAuto)

end function haloTooNarrow


!> Blending weight at position e (0-based) of an extended block whose slab has
!> n nodes and whose halo is w nodes wide: 1 in the middle, falling to 0 over
!> the 2w nodes centred on each cut, and 0 in any FFT padding beyond. The two
!> slabs that meet at a cut have weights sin(a) and cos(a) at each node, so
!> their squares sum to 1.

elemental real(kind=wp) function blendWeight(e, n, w)

  integer(kind=ip), intent(in) :: e, n, w
  real(kind=wp) :: tl, tr

  if (w == 0) then
    blendWeight = merge(1.0_wp, 0.0_wp, e < n)
    return
  end if
  tl = min(max((real(e, kind=wp) + 0.5_wp) / real(2 * w, kind=wp), 0.0_wp), 1.0_wp)
  tr = min(max((real(n + 2 * w - e, kind=wp) - 0.5_wp) / real(2 * w, kind=wp), 0.0_wp), 1.0_wp)
  blendWeight = fade(tl) * fade(tr)

contains

  pure real(kind=wp) function fade(t)
    real(kind=wp), intent(in) :: t
    fade = sin(0.5_wp * pi * sin(0.5_wp * pi * t)**2)
  end function fade

end function blendWeight


!> Settle, before the first step, whether qDiffLocal can split this mesh, and
!> with what halo. Collective, and every rank reaches the same answer. Stops
!> the run if an explicit iDiffHalo is too wide.
!> @param[in] kz2Carrier Carrier wavenumber of each field band (0 unaveraged)
!> @param[in] qSmooth Smooth filter on
!> @param[in] qFilt Low band filtered (qFilter)
!> @param[in] damp Low-band damping, e-folds per period (sFiltDamp)
!> @param[out] qLocal Diffract locally; if false, use the global transform

subroutine setupLocalDiff(kz2Carrier, qSmooth, qFilt, damp, qLocal)

  real(kind=wp), intent(in) :: kz2Carrier(:), damp
  logical, intent(in) :: qSmooth, qFilt
  logical, intent(out) :: qLocal

  integer :: nproc, ierr, mine(2), iChoice
  integer(kind=ip) :: wAuto, wMax
  real(kind=wp) :: cutoff
  logical :: qShort

  nproc = tProcInfo_G%size
  nLoc = tTransInfo_G%loc_nz2
  myStart = tTransInfo_G%loc_z2_start
  nGlob = NZ2_G
  if (fieldMesh == iPeriodic) nGlob = NZ2_G - 1_ip

  allocate(starts(0:nproc-1), counts(0:nproc-1))
  mine = [int(myStart), int(nLoc)]
  call MPI_ALLGATHER(mine(1), 1, MPI_INTEGER, starts, 1, MPI_INTEGER, tProcInfo_G%comm, ierr)
  call MPI_ALLGATHER(mine(2), 1, MPI_INTEGER, counts, 1, MPI_INTEGER, tProcInfo_G%comm, ierr)

!     The kernel's width is known only for the smooth filter. chkDiffHalo has
!     rejected automatic with the hard one, and qShort = .false. would send it
!     to the global transform.

  cutoff = filterCutoff()
  qShort = qSmooth .and. (cutoff > 0.0_wp)
  wAuto = iHaloMin_CG
  if (qShort) then
    wAuto = autoDiffHalo(cutoff, sLengthOfElmZ2_G)
    if (qFilt) qShort = all(dampingEdgeJump(kz2Carrier, pi / sLengthOfElmZ2_G, cutoff, damp) &
                            <= sMaxEdgeJump_CG)
  end if

  wMax = maxDiffHalo(counts, nGlob, qDiffBlend)
  call pickDiffHalo(iDiffHalo, wAuto, qShort, wMax, wL, iChoice)
  qLocal = (iChoice == iHaloLocal_CG)

  if (tProcInfo_G%qroot) call reportHalo(iChoice, wAuto, wMax, qSmooth, qShort)

!     Every rank has the same counts, so every rank stops here together.

  if (iChoice == iHaloReject_CG) error stop "LocalDiff: iDiffHalo too wide"

end subroutine setupLocalDiff


!> Root-rank account of the halo setupLocalDiff settled on.
!> @param[in] iChoice Outcome of pickDiffHalo
!> @param[in] wAuto Width the kernel needs (autoDiffHalo)
!> @param[in] wMax Widest halo this decomposition takes (maxDiffHalo)
!> @param[in] qSmooth Smooth filter on
!> @param[in] qShort The kernel is short enough for some halo to hold it

subroutine reportHalo(iChoice, wAuto, wMax, qSmooth, qShort)

  integer, intent(in) :: iChoice
  integer(kind=ip), intent(in) :: wAuto, wMax
  logical, intent(in) :: qSmooth, qShort

  select case (iChoice)

  case (iHaloReject_CG)

    print "(a,i0,a)", " ERROR: iDiffHalo = ", wL, " is too wide for qDiffLocal on this z2 mesh."
    print "(a,i0,a,i0,a,i0,a)", "   The mesh has ", nGlob, " distinct z2 nodes over ", &
          count(counts > 0), " ranks; the largest slab is ", maxval(counts), " nodes."
    if (qDiffBlend .and. 2_ip * wL > minval(counts, mask=counts > 0)) then
      print "(a,i0,a)", "   qDiffBlend needs 2 * iDiffHalo <= the shortest slab (", &
            minval(counts, mask=counts > 0), " nodes)."
    end if
    if (2_ip * wL + maxval(counts) > nGlob) then
      print "(a)", "   A slab plus its two halos must not be longer than the mesh."
    end if
    if (qSmooth) then
      print "(a,i0,a)", "   Use iDiffHalo <= ", wMax, " at this rank count, or iDiffHalo = 0 to"
      print "(a)", "   have the width chosen, with global diffraction where it does not fit."
    else

!     iDiffHalo = 0 needs the smooth filter (chkDiffHalo), so don't offer it

      print "(a,i0,a)", "   Use iDiffHalo <= ", wMax, " at this rank count."
    end if

  case (iHaloGlobal_CG)

    print "(a)", " qDiffLocal: using global diffraction, with the real-space absorber."
    if (qShort) then
      print "(a,i0,a,i0,a)", "   The filter's kernel needs a halo of ", wAuto, &
            " nodes, and this z2 mesh takes at most ", wMax, " at"
      print "(a)", "   this rank count. Global diffraction is exact; fewer ranks or a longer"
      print "(a)", "   mesh would let it split."
    else
      print "(a)", "   No halo holds the filter's kernel here: an averaged band's edge falls in"
      print "(a)", "   the damped low band. Global diffraction is exact; to split, keep"
      print "(a)", "   lambdarPerCell away from 1/(2h) for each band h, or set qFilter = .false.."
    end if

  case default

    if (iDiffHalo == 0_ip) print "(a,i0,a)", " Local z2 diffraction: halo of ", wL, &
      " nodes chosen from the filter's kernel width"

!     When no halo is wide enough, wAuto is not a width to recommend

    if (qSmooth .and. (.not. qShort)) then
      print "(a)", " WARNING: no iDiffHalo holds the smooth filter's kernel on this mesh: an"
      print "(a)", "   averaged band's edge falls in the damped low band. Set iDiffHalo = 0 (global"
      print "(a)", "   diffraction here) or qFilter = .false., or keep lambdarPerCell away from"
      print "(a)", "   1/(2h) for each band h."
    else if (haloTooNarrow(iDiffHalo, wAuto, qSmooth)) then
      print "(a,i0,a,i0,a)", " WARNING: iDiffHalo = ", iDiffHalo, " is narrower than the ", &
            wAuto, " nodes the smooth filter's kernel needs,"
      print "(a)", "   so the local result will differ from the global one by more than ~1e-5."
      if (wAuto <= wMax) then
        print "(a)", "   Set iDiffHalo = 0 to have the width chosen."
      else
        print "(a,i0,a)", "   At this rank count at most ", wMax, " fit: use fewer ranks, or global"
        print "(a)", "   diffraction (iDiffHalo = 0 selects it here)."
      end if
    end if

  end select

end subroutine reportHalo


!> Build the halo exchange, buffers and FFT plans for the halo setupLocalDiff
!> settled on.

subroutine initLocal(qMeasure)

  logical, intent(in) :: qMeasure

  type(tRun), allocatable :: runs(:)
  integer :: p, me, nproc, i, flag
  integer(kind=ip) :: maxk, m
  integer(C_INT) :: nArr(1), howmanyC, strideC, distC
  real(kind=wp) :: Lext

  me = tProcInfo_G%rank
  nproc = tProcInfo_G%size
  nT1 = merge(NR_G, NX_G, qRadial_G)
  nT2 = merge(nModes_G, NY_G, qRadial_G)

  allocate(sends(0), recvs(0), selfs(0))
  do p = 0, nproc - 1
    call haloRuns(p, starts, counts, wL, nGlob, runs)
    do i = 1, size(runs)
      if (runs(i)%owner == me .and. p == me) then
        selfs = [selfs, runs(i)]
      else if (runs(i)%owner == me) then
        sends = [sends, runs(i)]
      else if (p == me) then
        recvs = [recvs, runs(i)]
      end if
    end do
  end do

  allocate(sbuf(size(sends)), sreq(size(sends)), sstats(MPI_STATUS_SIZE, max(size(sends), 1)))
  do i = 1, size(sends)
    allocate(sbuf(i)%a(nT1, nT2, sends(i)%n))
  end do

  if (qDiffBlend) then
    allocate(rbuf(size(recvs)), rreq(size(recvs)), rstats(MPI_STATUS_SIZE, max(size(recvs), 1)))
    do i = 1, size(recvs)
      allocate(rbuf(i)%a(nT1, nT2, recvs(i)%n))
    end do
  end if

  if (nLoc > 0) then
    nExt = niceLength(nLoc + 2_ip * wL)
    cbuf = fftw_alloc_complex(int(nT1 * nT2 * nExt, C_SIZE_T))
    call c_f_pointer(cbuf, Aext, [nT1, nT2, nExt])
    flag = merge(FFTW_MEASURE, FFTW_ESTIMATE, qMeasure)
    if (qRadial_G) then
      nArr(1) = int(nExt, C_INT)
      howmanyC = int(nT1 * nT2, C_INT)
      strideC = howmanyC
      distC = 1_C_INT
      fplanL = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                  Aext, nArr, strideC, distC, &
                                  Aext, nArr, strideC, distC, &
                                  FFTW_FORWARD, flag)
      bplanL = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                  Aext, nArr, strideC, distC, &
                                  Aext, nArr, strideC, distC, &
                                  FFTW_BACKWARD, flag)
      allocate(rSubL(NR_G, 0:iMaxAzimMode_G), rDiagL(NR_G, 0:iMaxAzimMode_G), &
               rSupL(NR_G, 0:iMaxAzimMode_G))
      do m = 0_ip, iMaxAzimMode_G
        call buildRadialLaplacian(r_f_G, r_c_G, r_dr_G, NR_G, m, &
                                  rSubL(:, m), rDiagL(:, m), rSupL(:, m))
      end do
    else
      fplanL = fftw_plan_dft_3d(int(nExt, C_INT), int(NY_G, C_INT), int(NX_G, C_INT), &
                                Aext, Aext, FFTW_FORWARD, flag)
      if (qAbsorbKz2) then
!       absorbPlane inverts x and y, so only z2 is left to do
        call initAbsorbKz2(NX_G, NY_G, sLengthOfElmX_G, sLengthOfElmY_G, NBX_G, NBY_G, &
                           sBeta_G, kx_G, ky_G, qMeasure)
        nArr(1) = int(nExt, C_INT)
        howmanyC = int(NX_G * NY_G, C_INT)
        bplanL = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                    Aext, nArr, howmanyC, 1_C_INT, &
                                    Aext, nArr, howmanyC, 1_C_INT, &
                                    FFTW_BACKWARD, flag)
      else
        bplanL = fftw_plan_dft_3d(int(nExt, C_INT), int(NY_G, C_INT), int(NX_G, C_INT), &
                                  Aext, Aext, FFTW_BACKWARD, flag)
      end if
      allocate(kperp2(NX_G, NY_G))
      do i = 1, NY_G
        kperp2(:, i) = kx_G**2 + ky_G(i-1)**2   ! kx_G, ky_G are 0-based
      end do
    end if
    allocate(kz2Ext(0:nExt-1))
    if (qDiffBlend) wBlend = blendWeight([(m, m = 0, nExt - 1)], nLoc, wL)
    Lext = real(nExt, kind=wp) * sLengthOfElmZ2_G
    maxk = ceiling(real(nExt, kind=wp) / 2.0_wp)
    do m = 0, nExt - 1
      if (m >= maxk) then
        kz2Ext(m) = 2.0_wp * pi * real(m - nExt, kind=wp) / Lext
      else
        kz2Ext(m) = 2.0_wp * pi * real(m, kind=wp) / Lext
      end if
    end do
  end if

  if (tProcInfo_G%qroot) then
    print "(a,i0,a,i0,a,i0,a)", " Local z2 diffraction: halo ", wL, " nodes, slab ", nLoc, &
          " -> FFT length ", nExt, " on rank 0"
    if (qDiffBlend) print "(a)", " Local z2 diffraction: neighbouring slabs blended over the halo"
  end if

  qInit = .true.

end subroutine initLocal


!> Diffract the FFTW-layout slab Afftw in place over a step h, and with
!> qAbsorbKz2 absorb it at the transverse boundaries. setupLocalDiff
!> must have chosen local diffraction first.

subroutine LocalDiffraction(h, kz2Carrier, rate, qSmooth, qFilt, qMeasure)

  real(kind=wp), intent(in) :: h, kz2Carrier, rate
  logical, intent(in) :: qSmooth, qFilt, qMeasure

  integer :: i, ierr, stat(MPI_STATUS_SIZE), cnt
  integer(kind=ip) :: l0, iz
  real(kind=wp) :: cutoff

  if (.not. qInit) call initLocal(qMeasure)

!     Post the halo slices this rank owns for its neighbours.

  do i = 1, size(sends)
    l0 = sends(i)%g0 - myStart
    sbuf(i)%a(:, :, :) = Afftw(:, :, l0+1:l0+sends(i)%n)
    cnt = 2 * int(size(sbuf(i)%a))
    call MPI_ISSEND(sbuf(i)%a, cnt, MPI_DOUBLE_PRECISION, sends(i)%dest, sends(i)%id, &
                    tProcInfo_G%comm, sreq(i), ierr)
  end do

  if (nLoc > 0) then
    Aext(:, :, wL+1:wL+nLoc) = Afftw(:, :, 1:nLoc)
    do i = 1, size(selfs)
      l0 = selfs(i)%g0 - myStart
      Aext(:, :, selfs(i)%e0+1:selfs(i)%e0+selfs(i)%n) = Afftw(:, :, l0+1:l0+selfs(i)%n)
    end do
!     Receive straight into the halo: a run of whole z2 slices of Aext is
!     contiguous, and the receive is blocking.

    do i = 1, size(recvs)
      cnt = 2 * int(nT1 * nT2 * recvs(i)%n)
      call MPI_RECV(Aext(:, :, recvs(i)%e0+1:recvs(i)%e0+recvs(i)%n), cnt, MPI_DOUBLE_PRECISION, &
                    recvs(i)%owner, recvs(i)%id, tProcInfo_G%comm, stat, ierr)
    end do
  end if

  if (size(sends) > 0) call MPI_WAITALL(size(sends), sreq, sstats, ierr)

  if (nLoc == 0) return

  if (qDiffBlend) then
    do iz = 1, nExt
      Aext(:, :, iz) = wBlend(iz) * Aext(:, :, iz)
    end do
  end if

  cutoff = filterCutoff()

  call fftw_execute_dft(fplanL, Aext, Aext)
  if (qRadial_G) then
    do iz = 0, nExt - 1
      call applyRadialSliceMethod(Aext(:, :, iz+1), NR_G, iMaxAzimMode_G, &
                                  rSubL, rDiagL, rSupL, sRadialDr0_G, &
                                  h, kz2Ext(iz) + kz2Carrier, kz2Ext(iz), &
                                  pi / sLengthOfElmZ2_G, cutoff, qSmooth, qFilt, rate, &
                                  iRadialCNSubsteps_G, iRadialDiffMethod_G)
    end do
  else
    do iz = 0, nExt - 1
      if (qSmooth) then
        call applySmoothSlice(Aext(:, :, iz+1), h, kz2Ext(iz) + kz2Carrier, kz2Ext(iz), &
                              pi / sLengthOfElmZ2_G, cutoff, qFilt, rate)
      else
        Aext(:, :, iz+1) = Aext(:, :, iz+1) * &
          diffTransfer(h, kperp2, kz2Ext(iz) + kz2Carrier, kz2Ext(iz), pi / sLengthOfElmZ2_G, &
                       cutoff, qSmooth, qFilt, rate)
      end if
      if (qAbsorbKz2) then
        call absorbPlane(Aext(:, :, iz+1), h, absorbKEff(kz2Ext(iz) + kz2Carrier, kz2Ext(iz), &
                                                         pi / sLengthOfElmZ2_G, cutoff))
      end if
    end do
  end if
  call fftw_execute_dft(bplanL, Aext, Aext)

  if (qRadial_G) then
    if (qDiffBlend) then
      do iz = 1, nExt
        Aext(:, :, iz) = (wBlend(iz) / real(nExt, kind=wp)) * Aext(:, :, iz)
      end do
      call returnOverlaps()
    else
      Afftw(:, :, 1:nLoc) = Aext(:, :, wL+1:wL+nLoc) / real(nExt, kind=wp)
    end if
  else if (qDiffBlend) then
    do iz = 1, nExt
      Aext(:, :, iz) = (wBlend(iz) / real(NX_G * NY_G * nExt, kind=wp)) * Aext(:, :, iz)
    end do
    call returnOverlaps()
  else
    Afftw(:, :, 1:nLoc) = Aext(:, :, wL+1:wL+nLoc) / real(NX_G * NY_G * nExt, kind=wp)
  end if

end subroutine LocalDiffraction


!> Blended slabs: form Afftw from this rank's own nodes plus the overlaps. The
!> halo exchange runs backwards: what was received into the halo goes back to
!> its owner, which adds it in. A rank with no slab takes no part, as it has no
!> runs in either direction.

subroutine returnOverlaps()

  integer :: i, ierr, stat(MPI_STATUS_SIZE), cnt
  integer(kind=ip) :: l0

  do i = 1, size(recvs)
    rbuf(i)%a(:, :, :) = Aext(:, :, recvs(i)%e0+1:recvs(i)%e0+recvs(i)%n)
    cnt = 2 * int(size(rbuf(i)%a))
    call MPI_ISSEND(rbuf(i)%a, cnt, MPI_DOUBLE_PRECISION, recvs(i)%owner, recvs(i)%id, &
                    tProcInfo_G%comm, rreq(i), ierr)
  end do

  Afftw(:, :, 1:nLoc) = Aext(:, :, wL+1:wL+nLoc)
  do i = 1, size(selfs)
    l0 = selfs(i)%g0 - myStart
    Afftw(:, :, l0+1:l0+selfs(i)%n) = Afftw(:, :, l0+1:l0+selfs(i)%n) + &
      Aext(:, :, selfs(i)%e0+1:selfs(i)%e0+selfs(i)%n)
  end do

  do i = 1, size(sends)
    l0 = sends(i)%g0 - myStart
    cnt = 2 * int(size(sbuf(i)%a))
    call MPI_RECV(sbuf(i)%a, cnt, MPI_DOUBLE_PRECISION, sends(i)%dest, sends(i)%id, &
                  tProcInfo_G%comm, stat, ierr)
    Afftw(:, :, l0+1:l0+sends(i)%n) = Afftw(:, :, l0+1:l0+sends(i)%n) + sbuf(i)%a
  end do

  if (size(recvs) > 0) call MPI_WAITALL(size(recvs), rreq, rstats, ierr)

end subroutine returnOverlaps

end module LocalDiff
