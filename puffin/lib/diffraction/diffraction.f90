! ###############################################
! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause
! ###############################################

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> This module contains subroutines for calculating the radiation diffraction
!> step.

module PDiff

use puffin_kinds, only: WP, IP
use puffin_mpiInfo, only: tProcInfo_G
use transforms, only: tr_time_s, tr_time_e, Afftw, transform, transform_radialz2, &
  tTransInfo_G, pi
use masks, only: getmask, getz2mask
use Globals, only: NX_G, NBX_G, NY_G, NBY_G, NZ2_G, NBZ2_G, sLengthOfElmX_G, sLengthOfElmY_G, &
  sLengthOfElmZ2_G, seedend, kx_G, ky_G, kz2_loc_G, sBeta_G, sfilt, fieldMesh, iPeriodic, &
  sperwaves_G, sElZ2_G, ffact, sStep, ioutInfo_G, qFilter, qAbsorbRealSpace, qAbsorbFused, &
  qSmoothFilter, qDiffLocal, qDiffBlend, sFiltDamp, qRadial_G, NR_G, nModes_G, iMaxAzimMode_G, &
  r_f_G, r_c_G, r_dr_G, r_mask_G, sRadialDr0_G, iRadialCNSubsteps_G, iRadialDiffMethod_G
use LocalDiff, only: applySmoothSlice, LocalDiffraction, setupLocalDiff, filterCutoff
use RadialGrid, only: buildRadialLaplacian, applyRadialSliceMethod
use puffin_fftwInfo, only: fftw_alloc_complex, fftw_free
use IO, only: tErrorLog_G, log_error
use parafield, only: redist2fftwlt, redistbackfft
use GlobalTypes, only: tSimulationContext
use averaging, only: getAvgCarrierKz2
use ParallelSetUp, only: Get_time
use mpi, only: MPI_ALLREDUCE, MPI_COMM_WORLD, MPI_DOUBLE_PRECISION, MPI_MAX

use, intrinsic :: iso_c_binding, only: C_DOUBLE_COMPLEX, C_PTR, C_SIZE_T, c_f_pointer

implicit none (type, external)
private

public :: diffractim, clearRadialLaplacian, IP, tProcInfo_G, WP

! Second FFTW-layout array for the fused absorber (qAbsorbFused): holds the
! boundary-layer part of the field, mask * A, while Afftw holds A. Allocated
! on first use with the same size and alignment as Afftw, so the global plans
! can run on it too.

type(C_PTR) :: bdata
complex(C_DOUBLE_COMPLEX), pointer :: Bfftw(:,:,:) => null()

! Cached radial Laplacian tridiagonals for global cylindrical diffraction
logical, save :: qRadialLapInit = .false.
real(kind=wp), allocatable, save :: rSubG(:,:), rDiagG(:,:), rSupG(:,:)




contains

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Setup parallel data structures for diffraction step, call diffraction
!> routine, then return data to nominal parallel distribution for RK4
!> integration.
!> @param[in] sStep Diffraction step size - distance to propagate field over.
!> @param[out] qDiffrctd Whether field has been diffracted.
!> @param[out] qOK Error flag.

subroutine diffractIM(sStep, &
                      qDiffrctd, qOK, ctx)

  implicit none (type, external)

  real(kind=wp), intent(in) :: sStep
  logical, intent(out) :: qDiffrctd, qOK
  type(tSimulationContext), intent(inout) :: ctx

  logical :: qOKL
  integer(kind=ip) :: ic
  real(kind=wp) :: bandFreq


  qOK = .false.


!      Change data layout to FFTW -

  call redist2FFTWlt(ctx%field)


!    Each field component diffracts independently, under the same operator
!    except for its carrier: in averaged mode a band's envelope sits on
!    exp(-i f z2/2rho), and diffracts at that band's physical wavenumber.

  do ic = 1, ctx%field%nComp

    bandFreq = 1.0_wp
    if (ctx%flags%period_averaged) bandFreq = ctx%field%band((ic + 1_ip) / 2_ip)%freq

    CALL DiffractionStep(sStep,&
         ctx%field%tre_fft(:,ic), ctx%field%tim_fft(:,ic),&
         bandFreq, ctx, qOKL)
    if (.not. qOKL) goto 1000

  end do

  qDiffrctd = .true.



!    Change back to wiggler data layout

  call redistbackFFT(ctx%field)


!              Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000  CALL log_error("Error in diffractIM",tErrorLog_G)

2000 CONTINUE


end subroutine diffractIM




!     ######################################################


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Multiplies Fourier Transformed field by complex exponential to diffract the
!> field. To diffract field, do \f$ A_\bot(\bar{z}+\Delta \bar{z}) =
!> A_\bot(\bar{z}) \exp(\frac{i \Delta \bar{z} (k_x^2 + k_y^2) }{2 k_{z2}}) \f$ :
!> see LT Campbell and BWJ McNeil, Physics of Plasmas 19, 093119 (2012)
!> @param[in] h Diffraction step size \f$ \Delta \bar{z} \f$
!> @param[out] qOK Error flag.

subroutine multiplyexp(h, kz2Carrier, rate, qOK)

  implicit none (type, external)

  real(kind=wp), intent(in) :: h

! Offset from the stored field's z2 wavenumber to the physical one: zero
! normally, and -f/2rho in averaged mode, where the arrays hold an envelope
! about the exp(-i f z2/2rho) carrier of their band (see getAvgCarrierKz2). Diffraction is
! frequency dependent, so it has to act on the physical wavenumber - offsetting
! it rather than freezing it at the carrier keeps diffraction correct across
! the band, and leaves the envelope's own kz2 = 0 mode diffracting exactly as
! the carrier did on a resolved mesh.

  real(kind=wp), intent(in) :: kz2Carrier

! Damping rate per unit zbar of the smooth filter's low band (qSmoothFilter).

  real(kind=wp), intent(in) :: rate

  logical, intent(out) :: qOK

  complex(kind=wp) :: posI            !< Imaginary unit

  integer(kind=IP) ::  &!< index
                      x_inc, &        !< loop index for nodes in x
                      y_inc, &        !< loop index for nodes in y
                      z2_inc          !< loop index for nodes in z2

  integer(kind=IP) :: loc_nz2         !< Local number of z2 nodes

  real(kind=wp) :: cutoff, &          !< Frequency cutoff for high pass filter
                   delz2, &           !< Mesh spacing in z2
                   kz2p               !< Physical z2 wavenumber of this mode

! The diffraction factor depends on x and y only through kx**2 + ky**2, and
! kx_G, ky_G are symmetric about zero, so each z2 slice needs exp() for only
! about a quarter of its transverse modes. ux, uy map each mode to its
! distinct value of kx**2, ky**2 (exact equality), and fac holds one slice's
! factors for each pair of distinct values: the same expression on the same
! operands as before, so the same result, but evaluated once per pair.

  integer(kind=ip), allocatable :: ux(:), uy(:)
  real(kind=wp), allocatable :: kx2u(:), ky2u(:)
  complex(kind=wp), allocatable :: fac(:,:)
  integer(kind=ip) :: ia, ib

!------------------------------------------------------
!                      Begin

  qOK = .false.

  posI=CMPLX(0.0,1.0,KIND=WP)
  delz2=sLengthOfElmZ2_G
  cutoff=2.0_WP*pi*sfilt/(real(nz2_G, kind = wp) * delz2)
  if ((fieldMesh == iPeriodic) .and. (sperwaves_G <= 1.1_wp) ) cutoff = 0.0_wp
  loc_nz2 = tTransInfo_G%loc_nz2

!      Smooth filter: one transfer function per mode, shared with LocalDiff.

  if (qSmoothFilter) then
    do z2_inc=0,loc_nz2-1_IP
      call applySmoothSlice(Afftw(:,:,z2_inc+1), h, kz2_loc_G(z2_inc) + kz2Carrier, &
                            kz2_loc_G(z2_inc), pi / delz2, cutoff, qFilter, rate)
    end do
    qOK = .true.
    return
  end if

!      Main loop, multiply FT field by exp factor

  allocate(ux(0:NX_G-1_IP), uy(0:NY_G-1_IP), kx2u(NX_G), ky2u(NY_G))
  call distinctValues(kx_G(0:NX_G-1_IP)**2, ux, kx2u)
  call distinctValues(ky_G(0:NY_G-1_IP)**2, uy, ky2u)
  allocate(fac(maxval(ux), maxval(uy)))

  do z2_inc=0,loc_nz2-1_IP

     kz2p = kz2_loc_G(z2_inc) + kz2Carrier

!    The high-pass filter's cutoff is defined on the physical wavenumber.
!    In averaged mode every mode the envelope mesh can hold is within
!    ~1/(2 lambdarPerCell) of its band's carrier, far above any sensible
!    sfilt, so the filter is inert there - which is the right answer, not
!    a special case: a cut at envelope kz2 = 0 would delete the carrier.

     if ((kz2p>cutoff) .or. (kz2p<-cutoff)) then

        if (kz2p/=0.0_WP) then

           do ib = 1, size(fac, 2)
              do ia = 1, size(fac, 1)
                 fac(ia, ib) = exp(posI*h*(kx2u(ia) + &
                                           ky2u(ib)) / &
                                   (2.0_WP*kz2p))
              end do
           end do

           do y_inc=0,NY_G-1_IP
              do x_inc=0,NX_G-1_IP
                 Afftw(x_inc+1,y_inc+1,z2_inc+1) = &
                            fac(ux(x_inc), uy(y_inc)) * &
                            Afftw(x_inc+1,y_inc+1,z2_inc+1)
              end do
           end do

        end if

     else

        if (qFilter) Afftw(:,:,z2_inc+1) = CMPLX(0.0, 0.0, C_DOUBLE_COMPLEX)

     end if

  end do

  deallocate(ux, uy, kx2u, ky2u, fac)

!              Set error flag and exit

  qOK = .true.

  GOTO 2000

      call log_error("Error in transforms:RearrangeExp",tErrorLog_G)

2000 continue

end subroutine multiplyexp

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Subroutine to perform free space radiation field diffraction
!> in the dimensionless scaled notation.
!> Diffraction step algorithm described in
!> LT Campbell and BWJ McNeil, Physics of Plasmas 19, 093119 (2012)
!> @param[in] h Diffraction step size \f$ \Delta \bar{z} \f$
!> @param[inout] sAr Real part of \f$ A_\bot \f$
!> @param[inout] sAi Imaginary part of \f$ A_\bot \f$
!> @param[in] bandFreq Carrier frequency of the band this component belongs to,
!> in units of the resonant frequency - averaged mode only, 1 for the fundamental.
!> @param[out] qOK Error flag.
!> @param ntrh Number of nodes in transverse mesh = nx * ny
!> @param ix Counter for mesh nodes in x
!> @param iy Counter for mesh nodes in y
!> @param iz Counter for mesh nodes in z2
!> @param qOKL local error flag
!> @param error Error integer for MPI calls

SUBROUTINE DiffractionStep(h, sAr, sAi, bandFreq, ctx, qOK)

  IMPLICIT NONE (type, external)
!
! Subroutine to perform free space radiation field diffraction
! in the dimensionless scaled notation.
! Diffraction step algorithm described in
! LT Campbell and BWJ McNeil, Physics of Plasmas 19, 093119 (2012)

  real(kind=wp), intent(in)      ::   h
  real(kind=wp), dimension(:), intent(inout)  :: sAr, sAi
  real(kind=wp), intent(in) :: bandFreq
  type(tSimulationContext), intent(inout) :: ctx
  logical, intent(out)  ::  qOK

  integer(kind=ip) :: ntrh, ix, iy, iz, n1, n2
  real(kind=wp) :: kz2Carrier, kRef, rate
  real(kind=wp), allocatable :: carriers(:)
  logical :: qOKL, qAbsRS
  logical, save :: qFirst = .true., qLocal = .false.
  integer(kind=ip) :: ib

!                      Begin

  qOK = .false.

!     In averaged mode the field arrays hold an envelope about the
!     exp(-i f z2/2rho) carrier of their band, so the physical z2 wavenumber of
!     a mode is its own kz2 plus this offset. Zero otherwise, leaving the
!     unaveraged path arithmetically identical.

  kz2Carrier = 0.0_wp
  if (ctx%flags%period_averaged) kz2Carrier = getAvgCarrierKz2(ctx%frame%rho, bandFreq)

!     Allocate arrays and get distributed FT of field.
!     Transforming from A(x,y,z2,zbar) to A(kx,ky,kz2,zbar)


  call Get_time(tr_time_s)

  if ((tProcInfo_G%qroot ) .and. (ioutInfo_G > 2) ) then
    print*," inside diffraction... ", ctx%lattice%cumulative_steps, &
           tr_time_s - ctx%integration%time_start
  end if


!  ALLOCATE(sA_local(0:tTransInfo_G%TOTAL_LOCAL_SIZE-1))
!  ALLOCATE(work(0:tTransInfo_G%TOTAL_LOCAL_SIZE-1))

  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot ) .and. (ioutInfo_G > 2)) then
    print*," allocating arrays took... ", tr_time_e-tr_time_s
  end if


  n1 = merge(NR_G, NX_G, qRadial_G)
  n2 = merge(nModes_G, NY_G, qRadial_G)
  ntrh = n1 * n2

  do iz = 1, tTransInfo_G%loc_nz2
    do iy = 1, n2
      do ix = 1, n1

        Afftw(ix,iy,iz) = CMPLX(sAr(ix + n1*(iy-1) + ntrh*(iz-1)), &
                     sAi(ix + n1*(iy-1) + ntrh*(iz-1)), C_DOUBLE_COMPLEX)

      end do
    end do
  end do

  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," assigning data took... ", tr_time_e-tr_time_s
  end if

!     Smooth filter's low-band damping: sFiltDamp e-folds per undulator
!     period, which is 4 pi rho in zbar.

  rate = sFiltDamp / (4.0_wp * pi * ctx%frame%rho)

!     PROTOTYPE: z2-local diffraction. No global transforms; the boundary
!     absorber has to be the local real-space one.
!
!     On a single rank (the serial build, or mpirun -n 1) the split has no
!     transpose to remove, and its halo only adds work and cuts the kernel's
!     tail, so fall back to the global transform. qDiffLocal still selects
!     the real-space absorber, so the physics matches the split's. The same
!     goes for an automatic halo that does not fit the mesh (setupLocalDiff).

  qAbsRS = qAbsorbRealSpace .or. qDiffLocal

!     At the first step, settle whether to split, for every band at once, and
!     say which of the prototype options are not doing what the deck asked, or
!     are running outside where they are exact.

  if (qFirst) then
    if (qDiffLocal .and. (tProcInfo_G%size > 1)) then
      if (ctx%flags%period_averaged) then
        carriers = [(getAvgCarrierKz2(ctx%frame%rho, ctx%field%band(ib)%freq), &
                     ib = 1, size(ctx%field%band))]
      else
        carriers = [0.0_wp]
      end if
      call setupLocalDiff(carriers, qSmoothFilter, qFilter, sFiltDamp, qLocal)
    end if
    if (tProcInfo_G%qroot) call reportDiffFlags(qLocal, qAbsRS)
    qFirst = .false.
  end if

  if (qLocal) then

    call LocalDiffraction(h, kz2Carrier, rate, qSmoothFilter, qFilter, tTransInfo_G%qMeasure)

    call Get_time(tr_time_e)
    if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
      print*," local diffraction took... ", tr_time_e-tr_time_s
    end if

    kRef = abs(kz2Carrier)
    if (kRef == 0.0_wp) kRef = 1.0_wp / (2.0_wp * ctx%frame%rho)
    if (qRadial_G) then
      call AbsorbRadialRealSpace(Afftw, h, kRef)
    else
      call AbsorbRealSpace(Afftw, h, kRef)
    end if

    call Get_time(tr_time_e)
    if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
      print*," absorption step took... ", tr_time_e-tr_time_s
    end if

    goto 1500

  end if

!     Cylindrical / radial global diffraction: 1D FFT in z2 + per-kz2 radial
!     Crank-Nicolson (or scaffolded DHT) solve + radial/z2 absorption.

  if (qRadial_G) then

    kRef = abs(kz2Carrier)
    if (kRef == 0.0_wp) kRef = 1.0_wp / (2.0_wp * ctx%frame%rho)
    call RadialDiffractionGlobal(h, kz2Carrier, kRef, rate, qAbsRS)

    call Get_time(tr_time_e)
    if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
      print*," radial diffraction took... ", tr_time_e-tr_time_s
    end if

    goto 1500

  end if

!     Fused spectral absorber: absorption and diffraction in one trip to
!     k-space, 3 global FFTs instead of 4.

  if (qAbsorbFused .and. (.not. qAbsRS)) then

    call FusedDiffractAbsorb(h, kz2Carrier, rate, qOKL)

    call Get_time(tr_time_e)
    if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
      print*," fused diffraction and absorption took... ", tr_time_e-tr_time_s
    end if

    goto 1500

  end if

  call Transform(tTransInfo_G%fplan, &
       Afftw, &
       qOKL)


  call Get_time(tr_time_e)  ! ...timing info

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," forward transform took... ", tr_time_e-tr_time_s
  end if

!    Multiply field by the exp factor to obtain A(kx,ky,kz2,zbar+h)

  call MultiplyExp(h, kz2Carrier, rate, qOKL)


  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," multiply exp took... ", tr_time_e-tr_time_s
  end if


!   Perform the backward Fourier transform to obtain A(x,y,z2,zbar+h)

  call Transform(tTransInfo_G%bplan, &
       Afftw, &
       qOKL)


  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," back transform took... ", tr_time_e-tr_time_s
  end if

!      Scale the field data to normalize transforms

  Afftw = Afftw/ffact


!      Now solve for the absorbing boundary layer

  if (qAbsRS) then
    kRef = abs(kz2Carrier)
    if (kRef == 0.0_wp) kRef = 1.0_wp / (2.0_wp * ctx%frame%rho)
    call AbsorbRealSpace(Afftw, h, kRef)
  else
    call AbsorptionStep(Afftw, sAr, sAi, h, kz2Carrier, ffact)
  end if

  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," absorption step took... ", tr_time_e-tr_time_s
  end if


!      assign data back to real and imag parts for integration
!                        through undulator

1500 continue

  do iz = 1, tTransInfo_G%loc_nz2
    do iy = 1, n2
      do ix = 1, n1

        sAr(ix + n1*(iy-1) + ntrh*(iz-1)) = real(Afftw(ix,iy,iz), kind=wp)
        sAi(ix + n1*(iy-1) + ntrh*(iz-1)) = aimag(Afftw(ix,iy,iz))

      end do
    end do
  end do

!              Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

      CALL log_error("Error in transforms:DiffractionStep",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE DiffractionStep

!***********************************************************


!> Root-rank notes on the prototype diffraction options, printed once: the
!> combinations where a flag the deck set is overridden, or where the z2-local
!> split runs with the hard high-pass cut it is not exact for.
!> @param[in] qLocal z2-local diffraction is in use (qDiffLocal on > 1 rank,
!> with a halo that fits)
!> @param[in] qAbsRS the real-space boundary absorber is in use

subroutine reportDiffFlags(qLocal, qAbsRS)

  implicit none (type, external)

  logical, intent(in) :: qLocal, qAbsRS

  if (qDiffLocal .and. (tProcInfo_G%size == 1)) print "(a)", &
    " qDiffLocal: one rank, so using global diffraction with the real-space absorber"

  if (qLocal .and. (.not. qSmoothFilter)) then
    print "(a)", " WARNING: qDiffLocal with the hard high-pass cut (qSmoothFilter = .false.)."
    print "(a)", "   That cut's z2 kernel falls off only as 1/distance, so the halo loses"
    print "(a)", "   its tail and the local result differs from the global one."
    if (.not. qDiffBlend) print "(a)", &
      "   Without qDiffBlend the loss also makes every step slightly amplifying."
    print "(a)", "   Set qSmoothFilter = .true. for a split that converges with the halo."
  end if

  if (qAbsorbFused .and. qAbsRS) print "(a)", &
    " qAbsorbFused: ignored, as qAbsorbRealSpace or qDiffLocal selects the real-space absorber"

  if (qDiffBlend .and. (.not. qLocal)) print "(a)", &
    " qDiffBlend: ignored, as this run does not use z2-local diffraction"

end subroutine reportDiffFlags

!***********************************************************


!> PROTOTYPE (qAbsorbFused): diffraction and the spectral boundary absorber
!> in one trip to k-space, with 3 global FFTs instead of 4.
!>
!> AbsorptionStep, after diffraction A1 = F^-1 H F A, forms
!>   A' = (1 - m) A1 + F^-1 D F (m A1) = A1 + F^-1 (D - 1) F (m A1),
!> where m is the boundary mask and D = exp(-h sBeta (|kx|+|ky|)/sqrt|2 kz2|).
!> Here the mask is taken from the field before diffraction instead:
!>   A' = F^-1 H [ F A + (D - 1) F (m A) ],
!> i.e. absorb, then diffract, within the step. Same absorber physics up to
!> that operator ordering; not bit-exact with the default.
!> On entry Afftw holds A in real space; on exit, A' in real space.

subroutine FusedDiffractAbsorb(h, kz2Carrier, rate, qOK)

  implicit none (type, external)

  real(kind=wp), intent(in) :: h, kz2Carrier, rate
  logical, intent(out) :: qOK

  real(kind=wp), allocatable :: mask(:), mask_z2(:)
  integer(kind=ip), allocatable :: ux(:), uy(:)
  real(kind=wp), allocatable :: kxu(:), kyu(:), fac(:,:)
  integer(kind=ip) :: loc_nz2, ix, iy, iz2, ia, ib
  real(kind=wp) :: kz2p, mxy
  logical :: qOKL

  qOK = .false.
  loc_nz2 = tTransInfo_G%loc_nz2

!     Second buffer, same size, shape and alignment as Afftw

  if (associated(Bfftw)) then
    if (any(shape(Bfftw) /= shape(Afftw))) then
      call fftw_free(bdata)
      nullify(Bfftw)
    end if
  end if
  if (.not. associated(Bfftw)) then
    bdata = fftw_alloc_complex(int(tTransInfo_G%total_local_size, kind=C_SIZE_T))
    call c_f_pointer(bdata, Bfftw, shape(Afftw))
  end if

!     Boundary layer, m A, with the composite mask AbsorptionStep uses

  allocate(mask(NX_G*NY_G), mask_z2(loc_nz2))
  call getMask(NX_G, NY_G, sLengthOfElmX_G, sLengthOfElmY_G, NBX_G, NBY_G, mask)

  if (loc_nz2 > 0) then
    mask_z2 = getZ2Mask(sLengthOfElmZ2_G, nZ2_G, loc_nz2, nBZ2_G, &
                        tTransInfo_G%loc_z2_start)
    if (fieldMesh == iPeriodic) mask_z2 = 0.0_wp
    do iz2 = 1_ip, loc_nz2
      do iy = 1_ip, NY_G
        do ix = 1_ip, NX_G
          mxy = mask(ix + (iy-1)*NX_G)
          Bfftw(ix, iy, iz2) = (mxy + mask_z2(iz2) * (1.0_wp - mxy)) * Afftw(ix, iy, iz2)
        end do
      end do
    end do
  end if

  call Transform(tTransInfo_G%fplan, Afftw, qOKL)
  call Transform(tTransInfo_G%fplan, Bfftw, qOKL)

!     F A + (D - 1) F (m A), with exp() once per distinct |kx|, |ky| pair

  allocate(ux(0:NX_G-1_IP), uy(0:NY_G-1_IP), kxu(NX_G), kyu(NY_G))
  call distinctValues(abs(kx_G(0:NX_G-1_IP)), ux, kxu)
  call distinctValues(abs(ky_G(0:NY_G-1_IP)), uy, kyu)
  allocate(fac(maxval(ux), maxval(uy)))

  do iz2 = 0_ip, loc_nz2 - 1_ip
    kz2p = kz2_loc_G(iz2) + kz2Carrier
    if (kz2p /= 0.0_wp) then
      do ib = 1, size(fac, 2)
        do ia = 1, size(fac, 1)
          fac(ia, ib) = exp(-h * sBeta_G * (kxu(ia) + kyu(ib)) / sqrt(abs(2.0_wp * kz2p))) - 1.0_wp
        end do
      end do
      do iy = 0_ip, NY_G - 1_ip
        do ix = 0_ip, NX_G - 1_ip
          Afftw(ix+1, iy+1, iz2+1) = Afftw(ix+1, iy+1, iz2+1) + &
                                     fac(ux(ix), uy(iy)) * Bfftw(ix+1, iy+1, iz2+1)
        end do
      end do
    end if
  end do

  deallocate(ux, uy, kxu, kyu, fac, mask, mask_z2)

!     Diffract, then back to real space

  call MultiplyExp(h, kz2Carrier, rate, qOKL)
  call Transform(tTransInfo_G%bplan, Afftw, qOKL)
  Afftw = Afftw / ffact

  qOK = .true.

end subroutine FusedDiffractAbsorb

!***********************************************************


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> This subroutine implements a boundary region
!> in the x, y and z2 directions.The boundary
!> layer absorbs the outgoing radiation to
!> minimize the reflections of the diffracted
!> radiation.
!> @param[inout] sAl Complex field \f$ A_\bot \f$
!> @param[in] h Diffraction step size \f$ \Delta \bar{z} \f$
!> @param[in] ffact Absorption coefficient

SUBROUTINE AbsorptionStep(sAl,sAnbr,sAnbi,h,kz2Carrier,ffact)

! This subroutine implements a boundary region
! in the x, y and z2 directions. The method used
! is similar to e.g. REF.
!
! The boundary layer absorbs the outgoing radiation
! to minimize the reflections of the diffracted
! radiation.
!
! Written by
! Dr L.T. Campbell
! University of Hamburg
! Oct 2013



!
! APPLY ABSORPTION FIRST IN THE TRANSVERSE DIRECTION,
! THEN IN THE LONGITUDINAL.
!
! SO, FIRST, TRANSVERSE MASK, THEN FT, THEN:
!
!          NEW_Af = Af * EXP(delz*beta*(-kx-ky)/kz2)
!
! i.e. EXPONENTIALLY DECREASE FREQUENCY COMPONENTS
! DEPENDANT ON *BOTH* TRANSVERSE AND LONGITUDINAL
! WAVENUMBER.
!
! THEN FFT BACK TO A.
!
! THEN APPLY LONGITUDINAL MASK, AND FFT AGAIN
!
! THEN ABSORB LONGITUDINAL PROP FROM DIFFRACTION
!
!
!
!                ARGUMENTS

  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: sAl(:,:,:)

! Real and imaginary parts of the part of the field the mask holds back from
! the absorbing transform, to be added back at the end - sAnb in the
! description above. Any array of the local mesh's size will do: the caller
! passes the real-valued field arrays it will overwrite with the result
! anyway, which saves allocating a field-sized complex scratch array on every
! call. Indexed like sAl, flattened.

  real(kind=wp), intent(inout) :: sAnbr(:), sAnbi(:)

  REAL(KIND=WP), INTENT(IN) :: h,ffact

! Offset from the stored field's z2 wavenumber to the physical one - zero
! normally, -f/2rho in averaged mode for a band of carrier frequency f
! (band%freq). See multiplyexp.

  REAL(KIND=WP), INTENT(IN) :: kz2Carrier

!               LOCAL ARGS

  REAL(KIND=WP), allocatable :: mask(:), mask_z2(:)
  COMPLEX(KIND=WP) :: posI, sAnb
  INTEGER(KIND=IP) :: iz2, x_inc, y_inc, z2_inc, ix, iy, ind
  INTEGER(KIND=IP) :: loc_nz2
  REAL(KIND=WP) :: kz2p
  LOGICAL :: qOKL

  integer(kind=ip), allocatable :: ux(:), uy(:)
  real(kind=wp), allocatable :: kxu(:), kyu(:), fac(:,:)
  integer(kind=ip) :: ia, ib

! ############################

  loc_nz2 = tTransInfo_G%loc_nz2

! ****************************

  allocate(mask(NX_G*NY_G), mask_z2(tTransInfo_G%loc_nz2))

! ****************************



  posI=CMPLX(0.0,1.0,KIND=WP)

  CALL getMask(NX_G, NY_G, sLengthOfElmX_G, sLengthOfElmY_G, &
               NBX_G, NBY_G, mask)



!  Now also using boundary in z2....so mask in z2 is....

  IF (loc_nz2 > 0) THEN

    mask_z2 = getZ2Mask(sLengthOfElmZ2_G, nZ2_G, tTransInfo_G%loc_nz2,   &
                         nBZ2_G, tTransInfo_G%loc_z2_start)

    if (fieldMesh == iPeriodic) mask_z2 = 0.0_wp

!!!!!      sAl is local      !!!!!
!!!!!      goes from 0,total_local_size     !!!!!!!



    do iz2 = 1_IP, loc_nz2
      do iy = 1_ip, ny_g
        do ix = 1_ip, nx_g

          sAnb = (1.0_WP - (mask(ix+((iy-1)*nx_g)) +  &
                  ( mask_z2(iz2) *  (1.0_WP - mask(ix+((iy-1)*nx_g) ) ) ) ) ) * &
                  sAl(ix,iy,iz2)

          ind = ix + nx_g*(iy-1) + nx_g*ny_g*(iz2-1)
          sAnbr(ind) = real(sAnb, kind=wp)
          sAnbi(ind) = aimag(sAnb)

!    sAnb(NX_G*NY_G*iz2 : NX_G*NY_G*(iz2+1_IP) - 1_IP) =   (1.0_WP - mask_z2(iz2)) * &
!      sAnb(NX_G*NY_G*iz2 : NX_G*NY_G*(iz2+1_IP) - 1_IP)

          sAl(ix, iy, iz2) = (mask(ix+((iy-1)*nx_g))   +  &
                  ( mask_z2(iz2) *  (1.0_WP - mask(ix+((iy-1)*nx_g) ) ) ) ) * &
                  sAl(ix,iy,iz2)

        end do
      end do
    end do

  end if

!     FFT sAb

  CALL Transform(tTransInfo_G%fplan, sAl, qOKL)

!     Apply filter, by decreasing fourier coefficients

!     The absorption factor depends on x and y only through |kx| + |ky|, so,
!     as in multiplyexp, exp() is evaluated once per pair of distinct |kx|,
!     |ky| values in each slice, on the same operands as before.
!
!     The loop forming the factors must not be vectorised: the compiler would
!     then call a SIMD exp (glibc's libmvec), whose results are not
!     guaranteed to match the scalar exp the per-node loop always used. Hence
!     the NOVECTOR directive, which other compilers treat as a comment.

  allocate(ux(0:NX_G-1_IP), uy(0:NY_G-1_IP), kxu(NX_G), kyu(NY_G))
  call distinctValues(abs(kx_G(0:NX_G-1_IP)), ux, kxu)
  call distinctValues(abs(ky_G(0:NY_G-1_IP)), uy, kyu)
  allocate(fac(maxval(ux), maxval(uy)))

  do z2_inc=0,loc_nz2-1_IP

    kz2p = kz2_loc_G(z2_inc) + kz2Carrier

    if (kz2p/=0.0_WP) then

      do ib = 1, size(fac, 2)
!GCC$ novector
        do ia = 1, size(fac, 1)
          fac(ia, ib) = exp(-h*sBeta_G*(kxu(ia) + &
                        kyu(ib)) / &
                        (sqrt(abs(2.0_WP * kz2p))))
        end do
      end do

      do y_inc=0,NY_G-1_IP
        do x_inc=0,NX_G-1_IP
          sAl(x_inc+1,y_inc+1,z2_inc+1) = fac(ux(x_inc), uy(y_inc)) * &
                         sAl(x_inc+1,y_inc+1,z2_inc+1)
        end do
      end do

    end if

  end do

  deallocate(ux, uy, kxu, kyu, fac)

!     Inverse FFT

  call transform(tTransInfo_G%bplan, sAl, qOKL)

!CALL MPI_BARRIER(tProcInfo_G%comm,error)

!  IF (.NOT. qOKL) GOTO 1000

!     Scale the field data to normalize transforms

  sAl = sAl / ffact

!     Recombine masked field around boundary with remainder

  do iz2 = 1_IP, loc_nz2
    do iy = 1_ip, ny_g
      do ix = 1_ip, nx_g
        ind = ix + nx_g*(iy-1) + nx_g*ny_g*(iz2-1)
        sAl(ix,iy,iz2) = sAl(ix,iy,iz2) + cmplx(sAnbr(ind), sAnbi(ind), kind=wp)
      end do
    end do
  end do


  deallocate(mask, mask_z2)

END SUBROUTINE AbsorptionStep



!> @brief
!> Real-space alternative to AbsorptionStep, selected by qAbsorbRealSpace.
!> Damps the field in the same boundary layer, with the same composite x/y/z2
!> mask, by the local factor exp(-h * sBeta * kbar / sqrt(2 kRef) * mask),
!> where kbar = <|kx|> + <|ky|> over the mesh's transverse modes and kRef the
!> resonant (band carrier) z2 wavenumber. That is AbsorptionStep's spectral
!> rate averaged over k_perp at resonance, so the layer absorbs about as
!> strongly, but without the frequency and angle dependence - and without
!> the second forward/back 3D FFT pair, which is half the diffraction cost.
!> @param[inout] sAl Complex field \f$ A_\bot \f$, in real space
!> @param[in] h Diffraction step size \f$ \Delta \bar{z} \f$
!> @param[in] kRef Resonant z2 wavenumber the absorption rate is set at

SUBROUTINE AbsorbRealSpace(sAl, h, kRef)

  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: sAl(:,:,:)
  REAL(KIND=WP), INTENT(IN) :: h, kRef

  REAL(KIND=WP), allocatable :: mask(:), mask_z2(:), dampxy(:,:)
  REAL(KIND=WP) :: rate, kbar
  INTEGER(KIND=IP) :: loc_nz2, ix, iy, iz2

  loc_nz2 = tTransInfo_G%loc_nz2
  if (loc_nz2 <= 0) return

  kbar = sum(abs(kx_G)) / real(NX_G, kind=wp) + &
         sum(abs(ky_G)) / real(NY_G, kind=wp)
  rate = h * sBeta_G * kbar / sqrt(2.0_WP * kRef)

  allocate(mask(NX_G*NY_G), mask_z2(loc_nz2), dampxy(NX_G, NY_G))

  CALL getMask(NX_G, NY_G, sLengthOfElmX_G, sLengthOfElmY_G, &
               NBX_G, NBY_G, mask)
  mask_z2 = getZ2Mask(sLengthOfElmZ2_G, nZ2_G, loc_nz2, &
                      nBZ2_G, tTransInfo_G%loc_z2_start)
  if (fieldMesh == iPeriodic) mask_z2 = 0.0_wp

! Slices outside the z2 boundary share one transverse damping profile

  dampxy = reshape(exp(-rate * mask), [NX_G, NY_G])

  do iz2 = 1_IP, loc_nz2
    if (mask_z2(iz2) == 0.0_WP) then
      sAl(:, :, iz2) = dampxy * sAl(:, :, iz2)
    else
      do iy = 1_IP, NY_G
        do ix = 1_IP, NX_G
          sAl(ix, iy, iz2) = exp(-rate * (mask(ix+((iy-1)*NX_G)) + &
                 mask_z2(iz2) * (1.0_WP - mask(ix+((iy-1)*NX_G))))) * &
                 sAl(ix, iy, iz2)
        end do
      end do
    end if
  end do

  deallocate(mask, mask_z2, dampxy)

END SUBROUTINE AbsorbRealSpace


!> Global cylindrical / radial diffraction step: 1D z2 FFT -> radial
!> Crank-Nicolson (or future DHT) solve per local kz2 slice -> inverse 1D z2
!> FFT -> radial/z2 boundary absorption.
!>
!> When qAbsRS is false and sBeta_G > 0, radial absorption is Strang-split
!> directly inside Crank-Nicolson with frequency-dependent rate
!>   sBeta * (pi / dr0) / sqrt(|2 kz2p|) * r_mask_G(r),
!> requiring zero extra FFTs, and z2 tail absorption is applied in real space.
!> When qAbsRS is true, both radial and z2 absorption are applied in real space
!> at kRef so global and qDiffLocal runs share identical absorber physics.

subroutine RadialDiffractionGlobal(h, kz2Carrier, kRef, rate, qAbsRS)

  real(kind=wp), intent(in) :: h, kz2Carrier, kRef, rate
  logical, intent(in) :: qAbsRS

  integer(kind=ip) :: m, iz, loc_nz2
  real(kind=wp) :: cutoff, kz2p, kBarR, z2Rate
  real(kind=wp) :: dampRate(NR_G)
  real(kind=wp), allocatable :: mask_z2(:)

  if (qRadialLapInit) then
    if (size(rSubG, 1) /= NR_G .or. ubound(rSubG, 2) /= iMaxAzimMode_G) then
      call clearRadialLaplacian()
    end if
  end if

  if (.not. qRadialLapInit) then
    allocate(rSubG(NR_G, 0:iMaxAzimMode_G), rDiagG(NR_G, 0:iMaxAzimMode_G), &
             rSupG(NR_G, 0:iMaxAzimMode_G))
    do m = 0_ip, iMaxAzimMode_G
      call buildRadialLaplacian(r_f_G, r_c_G, r_dr_G, NR_G, m, &
                                rSubG(:, m), rDiagG(:, m), rSupG(:, m))
    end do
    qRadialLapInit = .true.
  end if

  call Transform_RadialZ2(.true., Afftw)

  loc_nz2 = tTransInfo_G%loc_nz2
  cutoff = filterCutoff()
  kBarR = pi / sRadialDr0_G

  do iz = 0_ip, loc_nz2 - 1_ip
    kz2p = kz2_loc_G(iz) + kz2Carrier
    if ((.not. qAbsRS) .and. (sBeta_G > 0.0_wp) .and. (kz2p /= 0.0_wp)) then
      dampRate = (sBeta_G * kBarR / sqrt(abs(2.0_wp * kz2p))) * r_mask_G
      call applyRadialSliceMethod(Afftw(:, :, iz + 1_ip), NR_G, iMaxAzimMode_G, &
                                  rSubG, rDiagG, rSupG, sRadialDr0_G, &
                                  h, kz2p, kz2_loc_G(iz), pi / sLengthOfElmZ2_G, &
                                  cutoff, qSmoothFilter, qFilter, rate, &
                                  iRadialCNSubsteps_G, iRadialDiffMethod_G, dampRate)
    else
      call applyRadialSliceMethod(Afftw(:, :, iz + 1_ip), NR_G, iMaxAzimMode_G, &
                                  rSubG, rDiagG, rSupG, sRadialDr0_G, &
                                  h, kz2p, kz2_loc_G(iz), pi / sLengthOfElmZ2_G, &
                                  cutoff, qSmoothFilter, qFilter, rate, &
                                  iRadialCNSubsteps_G, iRadialDiffMethod_G)
    end if
  end do

  call Transform_RadialZ2(.false., Afftw)
  if (loc_nz2 > 0_ip) Afftw = Afftw / ffact

  if (qAbsRS) then
    call AbsorbRadialRealSpace(Afftw, h, kRef)
  else if ((fieldMesh /= iPeriodic) .and. (sBeta_G > 0.0_wp) .and. (loc_nz2 > 0_ip)) then
    allocate(mask_z2(loc_nz2))
    mask_z2 = getZ2Mask(sLengthOfElmZ2_G, NZ2_G, loc_nz2, NBZ2_G, tTransInfo_G%loc_z2_start)
    z2Rate = h * sBeta_G * kBarR / sqrt(2.0_wp * kRef)
    do iz = 1_ip, loc_nz2
      if (mask_z2(iz) > 0.0_wp) then
        Afftw(:, :, iz) = exp(-z2Rate * mask_z2(iz)) * Afftw(:, :, iz)
      end if
    end do
    deallocate(mask_z2)
  end if

end subroutine RadialDiffractionGlobal


!> Free cached global radial Laplacian tridiagonals on cleanup so subsequent
!> in-process runs rebuild them for any new (NR_G, iMaxAzimMode_G).

subroutine clearRadialLaplacian()

  if (allocated(rSubG)) deallocate(rSubG)
  if (allocated(rDiagG)) deallocate(rDiagG)
  if (allocated(rSupG)) deallocate(rSupG)
  qRadialLapInit = .false.

end subroutine clearRadialLaplacian


!> Real-space boundary absorber for the cylindrical / radial grid, matching
!> AbsorbRealSpace's rate (with kbar = pi / dr0) and composite r/z2 mask.

subroutine AbsorbRadialRealSpace(sAl, h, kRef)

  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: sAl(:,:,:)
  real(kind=wp), intent(in) :: h, kRef

  real(kind=wp), allocatable :: mask_z2(:)
  real(kind=wp) :: dampR(NR_G), rate, kBarR, mTot
  integer(kind=ip) :: loc_nz2, ir, im, iz2

  loc_nz2 = tTransInfo_G%loc_nz2
  if (loc_nz2 <= 0_ip .or. sBeta_G <= 0.0_wp) return

  kBarR = pi / sRadialDr0_G
  rate = h * sBeta_G * kBarR / sqrt(2.0_wp * kRef)
  dampR = exp(-rate * r_mask_G)

  allocate(mask_z2(loc_nz2))
  mask_z2 = getZ2Mask(sLengthOfElmZ2_G, NZ2_G, loc_nz2, NBZ2_G, tTransInfo_G%loc_z2_start)
  if (fieldMesh == iPeriodic) mask_z2 = 0.0_wp

  do iz2 = 1_ip, loc_nz2
    if (mask_z2(iz2) == 0.0_wp) then
      do im = 1_ip, nModes_G
        sAl(:, im, iz2) = dampR * sAl(:, im, iz2)
      end do
    else
      do im = 1_ip, nModes_G
        do ir = 1_ip, NR_G
          mTot = r_mask_G(ir) + mask_z2(iz2) * (1.0_wp - r_mask_G(ir))
          sAl(ir, im, iz2) = exp(-rate * mTot) * sAl(ir, im, iz2)
        end do
      end do
    end if
  end do

  deallocate(mask_z2)

end subroutine AbsorbRadialRealSpace


! PUT IN ANOTHER FILE
!**************************************************
!**************************************************
!**************************************************
!**************************************************

!**************************************************


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Sets field to zero behind electron beam.
!> @param[inout] sA Complex field \f$ A_\bot \f$
!> @param[in] ffact Absorption coefficient

SUBROUTINE clearA(sA, qOK)

! qOK       OUT      Error flag; if .false. error has occured

  IMPLICIT NONE (type, external)

  REAL(KIND=WP),INTENT(INOUT) :: sA(:)
  LOGICAL, INTENT(OUT) :: qOK
  INTEGER(KIND=IP) :: error,iz2A,nA,trans
  REAL(KIND=WP) :: loc_max,glo_max

!------------------------------------------------------
!                      Begin

  qOK = .FALSE.

! Set field to zero behind electrons...

! Find furthest back electron
  loc_max = MAXVAL(sElZ2_G)

  CALL MPI_ALLREDUCE(loc_max,glo_max,1,MPI_DOUBLE_PRECISION,&
       MPI_MAX,MPI_COMM_WORLD,error)

! Get corresponding node and increment by 1
  iz2A  = ceiling(glo_max/sLengthOfElmZ2_G)  + 2_IP

  trans=NX_G*NY_G
  nA=size(sA)/2

! Force trailing nodes = 0
  if (seedend<nA) then
    if (iz2A > seedend) then !if electron has passed end of seed
      if (iz2A < nA) then
        sA(((iz2A-1)*trans+1):nA)=0.0_WP !real
        sA(((iz2A-1)*trans+1+nA):2*nA)=0.0_WP !imag
      end if
    else
      sA(((seedend-1)*trans+1):nA)=0.0_WP !real
      sA(((seedend-1)*trans+1+nA):2*nA)=0.0_WP !imag
    end if
  end if
!Other initial condition is z2(0)=0
  sA(1:trans)=0.0_WP
  sA(nA+1:nA+trans)=0.0_WP

!              Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

      CALL log_error("Error in transforms:clearA",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE clearA

!**************************************************

!> Map each entry of v to an index into its distinct values, compared exactly.
!> On return u(1:maxval(map)) holds the distinct values, in order of first
!> appearance, and v(i) == u(map(i)) bit for bit. O(n * distinct), which is
!> nothing for a transverse mesh dimension.

subroutine distinctValues(v, map, u)

  real(kind=wp), intent(in) :: v(:)
  integer(kind=ip), intent(out) :: map(:)
  real(kind=wp), intent(out) :: u(:)

  integer(kind=ip) :: i, j, nu

  nu = 0_ip

  do i = 1, size(v, kind=ip)
    map(i) = 0_ip
    do j = 1, nu
      if (u(j) == v(i)) then
        map(i) = j
        exit
      end if
    end do
    if (map(i) == 0_ip) then
      nu = nu + 1_ip
      u(nu) = v(i)
      map(i) = nu
    end if
  end do

end subroutine distinctValues


end module PDiff
