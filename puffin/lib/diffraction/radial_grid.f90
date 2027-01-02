! ###############################################
! Copyright 2026, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause
! ###############################################

!> @brief
!> Cylindrical / radial transverse grid geometry, Crank-Nicolson finite-volume
!> diffraction solver, absorbing boundary mask, seed projection, and Parseval
!> power integration, plus the solver-method dispatch scaffold for a future
!> Discrete Hankel Transform (DHT) backend (UKFELs/Puffin#202).
!>
!> All routines here are pure / stateless with respect to MPI and globals so
!> they can be unit-tested directly (testRadialGrid.pf) and called from both
!> the global and z2-local cylindrical diffraction paths.
!>
!> Coordinate conventions:
!>   The field is expanded in truncated azimuthal Fourier modes m = -M .. +M:
!>     A_perp(r, phi, z2, zbar) = sum_{m=-M}^{M} A_m(r, z2, zbar) exp(i m phi).
!>   Because Puffin stores Cartesian field components (A_x - i A_y unaveraged,
!>   or B_x, B_y in averaged mode), free-space diffraction does not couple
!>   components, and each (component, m) obeys the scalar radial paraxial PDE
!>     d/dzbar A_m(r, kz2) = -(i / (2 kz2)) L_m A_m(r, kz2),
!>     L_m = (1/r) d/dr (r d/dr) - m^2 / r^2.
!>
!>   The radial grid uses cell-centered nodes r_c(j) = 0.5 * (r_f(j-1) + r_f(j))
!>   with faces r_f(0) = 0 and r_f(nr) = R_max, and exact annular cell areas
!>     A_cell(j) = pi * (r_f(j)^2 - r_f(j-1)^2) = 2 * pi * r_c(j) * dr(j).
!>   Finite-volume discretisation makes M * L_m (M = diag(A_cell)) strictly real
!>   symmetric negative-definite for every m and any radial stretching, so
!>   Crank-Nicolson conserves discrete radial power sum_j A_cell(j) |A_m(j)|^2
!>   to machine precision when absorption is off.

module RadialGrid

  use puffin_kinds, only: WP, IP
  use puffin_constants, only: pi

  implicit none (type, external)
  private

! Radial diffraction solver selectors (iRadialDiffMethod input)
  integer(kind=ip), parameter, public :: iRadialDiffCN_CG  = 1_ip  !< Crank-Nicolson FD (Thomas)
  integer(kind=ip), parameter, public :: iRadialDiffDHT_CG = 2_ip  !< Spectral DHT (scaffolded)

! Default threshold for automatic CN sub-stepping: keep h_sub / (2 |kz2| dr_min^2) <= this
  real(kind=wp), parameter, public :: sCNSubstepLimit_CG = 0.5_wp
  integer(kind=ip), parameter, public :: iCNMaxSubsteps_CG = 64_ip

  public :: buildRadialGrid, locateRadialCell, radialMask, buildRadialLaplacian, &
            cnSubsteps, cnStepRadial, applyRadialSlice, applyRadialSliceMethod, &
            projectGaussianSeedRadial, radialSlicePower, modeIndexToM, mToModeIndex

contains


!> Map 1-based mode array index im (1 .. 2*mMax + 1) to azimuthal order m (-mMax .. +mMax).

  pure integer(kind=ip) function modeIndexToM(im, mMax)

    integer(kind=ip), intent(in) :: im, mMax

    modeIndexToM = im - mMax - 1_ip

  end function modeIndexToM


!> Map azimuthal order m (-mMax .. +mMax) to 1-based mode array index (1 .. 2*mMax + 1).

  pure integer(kind=ip) function mToModeIndex(m, mMax)

    integer(kind=ip), intent(in) :: m, mMax

    mToModeIndex = m + mMax + 1_ip

  end function mToModeIndex


!> Build a cell-centered radial grid on [0, rMax] with optional geometric
!> stretching outside a uniform core of nCore cells.
!>
!> If stretch <= 1, all nr cells are uniform with dr = rMax / nr.
!> If stretch > 1, cells 1..nCore have uniform width dr0 and cells
!> nCore+1..nr have dr(j) = dr0 * stretch**(j - nCore), with dr0 chosen either
!> to hit rMax exactly (when dr0In <= 0) or taken from dr0In (updating rMax
!> accordingly, used when qFMesh fixes core resolution to the electron beam).

  pure subroutine buildRadialGrid(nr, nCoreIn, stretch, rMax, rFaces, rCenters, dr, rArea, &
                                  nCoreOut, dr0In)

    integer(kind=ip), intent(in) :: nr, nCoreIn
    real(kind=wp), intent(in) :: stretch
    real(kind=wp), intent(inout) :: rMax
    real(kind=wp), allocatable, intent(out) :: rFaces(:), rCenters(:), dr(:), rArea(:)
    integer(kind=ip), intent(out) :: nCoreOut
    real(kind=wp), intent(in), optional :: dr0In

    integer(kind=ip) :: j, nOut
    real(kind=wp) :: dr0, geomSum, ratio, rFixed

    allocate(rFaces(0:nr), rCenters(nr), dr(nr), rArea(nr))

    rFixed = -1.0_wp
    if (present(dr0In)) rFixed = dr0In

    if (stretch <= 1.0_wp .or. nCoreIn >= nr) then
      nCoreOut = nr
      if (rFixed > 0.0_wp) then
        dr0 = rFixed
      else
        dr0 = rMax / real(nr, kind=wp)
      end if
      dr = dr0
    else
      nCoreOut = max(1_ip, min(nCoreIn, nr))
      nOut = nr - nCoreOut
      if (rFixed > 0.0_wp) then
        dr0 = rFixed
      else
        ! Sum_{k=1}^{nOut} stretch^k = stretch * (stretch^nOut - 1) / (stretch - 1)
        geomSum = stretch * (stretch**nOut - 1.0_wp) / (stretch - 1.0_wp)
        dr0 = rMax / (real(nCoreOut, kind=wp) + geomSum)
      end if
      dr(1:nCoreOut) = dr0
      ratio = 1.0_wp
      do j = nCoreOut + 1_ip, nr
        ratio = ratio * stretch
        dr(j) = dr0 * ratio
      end do
    end if

    rFaces(0) = 0.0_wp
    do j = 1_ip, nr
      rFaces(j) = rFaces(j - 1_ip) + dr(j)
      rCenters(j) = 0.5_wp * (rFaces(j - 1_ip) + rFaces(j))
      rArea(j) = pi * (rFaces(j)**2 - rFaces(j - 1_ip)**2)
    end do

    rMax = rFaces(nr)

  end subroutine buildRadialGrid


!> Locate the lower bracketing cell center index j such that
!> rCenters(j) <= r < rCenters(j+1), for r in [rCenters(1), rCenters(nrMax)).
!> Uses O(1) arithmetic inside the uniform core and binary search outside it.
!> Callers handle r < rCenters(1) (near-axis cell) and r >= rCenters(nrMax)
!> (out-of-bounds) before calling this.

  pure integer(kind=ip) function locateRadialCell(r, rCenters, nCore, dr0, nrMax) result(j)

    real(kind=wp), intent(in) :: r, rCenters(:), dr0
    integer(kind=ip), intent(in) :: nCore, nrMax

    integer(kind=ip) :: lo, hi, mid, nCoreEff

    nCoreEff = min(nCore, nrMax)
    if (nCoreEff >= 2_ip .and. r < rCenters(nCoreEff)) then
      j = floor((r - rCenters(1)) / dr0, kind=ip) + 1_ip
      j = max(1_ip, min(j, nCoreEff - 1_ip))
      ! Guard against cumulative floating-point drift in rCenters
      do while (j > 1_ip .and. r < rCenters(j))
        j = j - 1_ip
      end do
      do while (j < nrMax - 1_ip .and. r >= rCenters(j + 1_ip))
        j = j + 1_ip
      end do
      return
    end if

    lo = max(1_ip, min(nCoreEff, nrMax - 1_ip))
    hi = nrMax
    do while (hi - lo > 1_ip)
      mid = (lo + hi) / 2_ip
      if (rCenters(mid) <= r) then
        lo = mid
      else
        hi = mid
      end if
    end do
    j = lo

  end function locateRadialCell


!> Smooth 1D radial absorbing mask over the outermost nBound radial cells.
!> Zero in the interior 1 .. nr - nBound, rising as cos^2 from 0 at cell
!> (nr - nBound + 1) to 1 at cell nr (matching the cos^2 profile of Mask1D2
!> in masks.f90). Returns all zeros when nBound <= 0.

  pure subroutine radialMask(rCenters, nr, nBound, mask)

    real(kind=wp), intent(in) :: rCenters(:)
    integer(kind=ip), intent(in) :: nr, nBound
    real(kind=wp), intent(out) :: mask(nr)

    integer(kind=ip) :: j, jStart
    real(kind=wp) :: lb, rOuter

    mask = 0.0_wp
    if (nBound <= 0_ip .or. nr <= 1_ip) return

    jStart = max(1_ip, nr - nBound + 1_ip)
    rOuter = rCenters(nr)
    lb = rOuter - rCenters(jStart)
    if (lb <= 0.0_wp) then
      mask(nr) = 1.0_wp
      return
    end if

    do j = jStart, nr
      mask(j) = cos(pi * (rCenters(j) - rOuter) / (2.0_wp * lb))**2
    end do

  end subroutine radialMask


!> Assemble the finite-volume tridiagonal radial Laplacian L_m:
!>   (L_m u)_j = sub(j)*u(j-1) + diag(j)*u(j) + sup(j)*u(j+1),
!> with zero flux at r_f(0) = 0 and homogeneous Dirichlet u(r_f(nr)) = 0
!> at the outer boundary.
!>
!> Because diag(A_cell) * L_m is real symmetric negative-definite, Crank-Nicolson
!> is unconditionally unitary in the A_cell-weighted inner product.

  pure subroutine buildRadialLaplacian(rFaces, rCenters, dr, nr, m, sub, diag, sup)

    real(kind=wp), intent(in) :: rFaces(0:), rCenters(:), dr(:)
    integer(kind=ip), intent(in) :: nr, m
    real(kind=wp), intent(out) :: sub(nr), diag(nr), sup(nr)

    integer(kind=ip) :: j
    real(kind=wp) :: invCell, cLeft, cRight, m2

    m2 = real(m * m, kind=wp)

    ! Inner cell j = 1: zero flux across r_f(0) = 0
    invCell = 1.0_wp / (rCenters(1) * dr(1))
    sub(1) = 0.0_wp
    if (nr == 1_ip) then
      sup(1) = 0.0_wp
      diag(1) = -invCell * (2.0_wp * rFaces(1) / dr(1)) - m2 / (rCenters(1)**2)
      return
    else
      cRight = invCell * rFaces(1) / (rCenters(2) - rCenters(1))
      sup(1) = cRight
      diag(1) = -cRight - m2 / (rCenters(1)**2)
    end if

    do j = 2_ip, nr - 1_ip
      invCell = 1.0_wp / (rCenters(j) * dr(j))
      cLeft = invCell * rFaces(j - 1_ip) / (rCenters(j) - rCenters(j - 1_ip))
      cRight = invCell * rFaces(j) / (rCenters(j + 1_ip) - rCenters(j))
      sub(j) = cLeft
      sup(j) = cRight
      diag(j) = -(cLeft + cRight) - m2 / (rCenters(j)**2)
    end do

    ! Outer cell j = nr: homogeneous Dirichlet u(r_f(nr)) = 0
    invCell = 1.0_wp / (rCenters(nr) * dr(nr))
    cLeft = invCell * rFaces(nr - 1_ip) / (rCenters(nr) - rCenters(nr - 1_ip))
    sub(nr) = cLeft
    sup(nr) = 0.0_wp
    diag(nr) = -cLeft - invCell * (2.0_wp * rFaces(nr) / dr(nr)) - m2 / (rCenters(nr)**2)

  end subroutine buildRadialLaplacian


!> Choose the number of Crank-Nicolson sub-steps for a slice at physical
!> wavenumber kz2p over step h. If nFixed > 0, returns nFixed; otherwise
!> ensures |h_sub / (2 kz2p drMin^2)| <= sCNSubstepLimit_CG, capped at
!> iCNMaxSubsteps_CG.

  pure integer(kind=ip) function cnSubsteps(h, kz2p, drMin, nFixed)

    real(kind=wp), intent(in) :: h, kz2p, drMin
    integer(kind=ip), intent(in) :: nFixed

    real(kind=wp) :: theta

    if (nFixed > 0_ip) then
      cnSubsteps = nFixed
      return
    end if

    if (kz2p == 0.0_wp .or. drMin <= 0.0_wp) then
      cnSubsteps = 1_ip
      return
    end if

    theta = abs(h / (2.0_wp * kz2p * drMin * drMin))
    cnSubsteps = max(1_ip, min(iCNMaxSubsteps_CG, ceiling(theta / sCNSubstepLimit_CG, kind=ip)))

  end function cnSubsteps


!> Advance one radial profile u(1:nr) for azimuthal order m over step h at
!> physical wavenumber kz2p using Crank-Nicolson + Thomas tridiagonal solve:
!>   (I + i * alpha * L_m) u^{n+1} = (I - i * alpha * L_m) u^n,
!> where alpha = h_sub / (4 * kz2p).
!>
!> Optional radial damping rate dampRate(1:nr) >= 0 is applied symmetrically
!> (Strang split: half-step exp before, half-step exp after), keeping the
!> step strictly monotone and O(h^2) accurate with zero extra transforms.

  pure subroutine cnStepRadial(u, sub, diag, sup, nr, h, kz2p, nSub, dampRate)

    complex(kind=wp), intent(inout) :: u(nr)
    real(kind=wp), intent(in) :: sub(nr), diag(nr), sup(nr)
    integer(kind=ip), intent(in) :: nr, nSub
    real(kind=wp), intent(in) :: h, kz2p
    real(kind=wp), intent(in), optional :: dampRate(nr)

    integer(kind=ip) :: j, isub
    real(kind=wp) :: hSub, alpha
    complex(kind=wp) :: ia, lhsD, lhsL, lhsU, rhsVal
    complex(kind=wp) :: invPiv(nr), cPrime(nr), dPrime(nr)
    real(kind=wp) :: halfDecay(nr)
    logical :: qDamp

    if (kz2p == 0.0_wp .or. h == 0.0_wp) return

    qDamp = present(dampRate)
    hSub = h / real(nSub, kind=wp)
    alpha = hSub / (4.0_wp * kz2p)
    ia = cmplx(0.0_wp, alpha, kind=wp)

    if (qDamp) halfDecay = exp(-0.5_wp * hSub * dampRate)

    ! Forward-elimination multipliers depend only on the matrix (constant across sub-steps)
    lhsD = (1.0_wp, 0.0_wp) + ia * diag(1)
    invPiv(1) = (1.0_wp, 0.0_wp) / lhsD
    cPrime(1) = (ia * sup(1)) * invPiv(1)

    do j = 2_ip, nr
      lhsL = ia * sub(j)
      lhsD = (1.0_wp, 0.0_wp) + ia * diag(j)
      lhsU = ia * sup(j)
      invPiv(j) = (1.0_wp, 0.0_wp) / (lhsD - lhsL * cPrime(j - 1_ip))
      cPrime(j) = lhsU * invPiv(j)
    end do

    do isub = 1_ip, nSub

      if (qDamp) u = halfDecay * u

      ! Form RHS = (I - i * alpha * L_m) u and run Thomas forward sweep
      rhsVal = ((1.0_wp, 0.0_wp) - ia * diag(1)) * u(1)
      if (nr >= 2_ip) rhsVal = rhsVal - (ia * sup(1)) * u(2)
      dPrime(1) = rhsVal * invPiv(1)

      do j = 2_ip, nr
        rhsVal = -(ia * sub(j)) * u(j - 1_ip) + ((1.0_wp, 0.0_wp) - ia * diag(j)) * u(j)
        if (j < nr) rhsVal = rhsVal - (ia * sup(j)) * u(j + 1_ip)
        lhsL = ia * sub(j)
        dPrime(j) = (rhsVal - lhsL * dPrime(j - 1_ip)) * invPiv(j)
      end do

      ! Back substitution
      u(nr) = dPrime(nr)
      do j = nr - 1_ip, 1_ip, -1_ip
        u(j) = dPrime(j) - cPrime(j) * u(j + 1_ip)
      end do

      if (qDamp) u = halfDecay * u

    end do

  end subroutine cnStepRadial


!> Apply one diffraction slice (all azimuthal modes m = -mMax .. +mMax at a
!> single kz2) using the selected radial diffraction method.
!>
!> Dispatches cleanly between Crank-Nicolson (iRadialDiffCN_CG) and the
!> scaffolded Discrete Hankel Transform slot (iRadialDiffDHT_CG).

  subroutine applyRadialSliceMethod(slab, nr, mMax, subAll, diagAll, supAll, drMin, &
                                    h, kz2p, kGrid, kNyq, cutoff, qSmooth, qFilt, rate, &
                                    nFixedSub, iMethod, dampRate)

    complex(kind=wp), intent(inout) :: slab(nr, 2*mMax + 1)
    integer(kind=ip), intent(in) :: nr, mMax, nFixedSub, iMethod
    real(kind=wp), intent(in) :: subAll(nr, 0:mMax), diagAll(nr, 0:mMax), supAll(nr, 0:mMax)
    real(kind=wp), intent(in) :: drMin, h, kz2p, kGrid, kNyq, cutoff, rate
    logical, intent(in) :: qSmooth, qFilt
    real(kind=wp), intent(in), optional :: dampRate(nr)

    select case (iMethod)

    case (iRadialDiffCN_CG)
      if (present(dampRate)) then
        call applyRadialSlice(slab, nr, mMax, subAll, diagAll, supAll, drMin, &
                              h, kz2p, kGrid, kNyq, cutoff, qSmooth, qFilt, rate, &
                              nFixedSub, dampRate)
      else
        call applyRadialSlice(slab, nr, mMax, subAll, diagAll, supAll, drMin, &
                              h, kz2p, kGrid, kNyq, cutoff, qSmooth, qFilt, rate, &
                              nFixedSub)
      end if

    case (iRadialDiffDHT_CG)
      ! Scaffold for follow-up Discrete Hankel Transform solver (UKFELs/Puffin#202).
      error stop "RadialGrid: Discrete Hankel Transform solver " // &
                 "(iRadialDiffMethod = 2) is not yet implemented"

    case default
      error stop "RadialGrid: unknown iRadialDiffMethod"

    end select

  end subroutine applyRadialSliceMethod


!> Apply Crank-Nicolson diffraction and high-pass filtering (hard or smooth)
!> to one kz2 slice across all azimuthal modes im = 1 .. 2*mMax + 1.
!>
!> The smooth filter uses the exact same erf cutoff window S, Nyquist taper U,
!> and Gaussian low-band damping D as LocalDiff::diffTransfer:
!>   u_out = D * [ (1 - S*U) * u_in + S*U * P_CN(h) * u_in ],
!> which is strictly non-amplifying (|T| <= 1) and preserves the short z2
!> kernel that qDiffLocal requires.

  pure subroutine applyRadialSlice(slab, nr, mMax, subAll, diagAll, supAll, drMin, &
                                   h, kz2p, kGrid, kNyq, cutoff, qSmooth, qFilt, rate, &
                                   nFixedSub, dampRate)

    complex(kind=wp), intent(inout) :: slab(nr, 2*mMax + 1)
    integer(kind=ip), intent(in) :: nr, mMax, nFixedSub
    real(kind=wp), intent(in) :: subAll(nr, 0:mMax), diagAll(nr, 0:mMax), supAll(nr, 0:mMax)
    real(kind=wp), intent(in) :: drMin, h, kz2p, kGrid, kNyq, cutoff, rate
    logical, intent(in) :: qSmooth, qFilt
    real(kind=wp), intent(in), optional :: dampRate(nr)

    integer(kind=ip) :: im, mAbs, nModes, nSub
    real(kind=wp) :: su, dFac
    real(kind=wp) :: halfDecay(nr), fullDecay(nr)
    complex(kind=wp) :: uWork(nr)
    logical :: qDamp

    nModes = 2_ip * mMax + 1_ip
    qDamp = present(dampRate)

    if (.not. qSmooth) then
      if ((kz2p > cutoff) .or. (kz2p < -cutoff)) then
        if (kz2p /= 0.0_wp) then
          nSub = cnSubsteps(h, kz2p, drMin, nFixedSub)
          do im = 1_ip, nModes
            mAbs = abs(modeIndexToM(im, mMax))
            if (qDamp) then
              call cnStepRadial(slab(:, im), subAll(:, mAbs), diagAll(:, mAbs), &
                                supAll(:, mAbs), nr, h, kz2p, nSub, dampRate)
            else
              call cnStepRadial(slab(:, im), subAll(:, mAbs), diagAll(:, mAbs), &
                                supAll(:, mAbs), nr, h, kz2p, nSub)
            end if
          end do
        end if
      else
        if (qFilt) then
          slab = (0.0_wp, 0.0_wp)
        else if (qDamp) then
          fullDecay = exp(-h * dampRate)
          do im = 1_ip, nModes
            slab(:, im) = fullDecay * slab(:, im)
          end do
        end if
      end if
      return
    end if

    ! Smooth filter path (identical S, U, D to LocalDiff::applySmoothSlice).
    ! When radial damping is supplied, Strang-split it around the entire
    ! (1 - su)*I + su*P_CN update so the absorbing layer acts uniformly across
    ! all frequencies (including the Nyquist taper and low-k band where su -> 0).
    su = smoothWindowLocal(abs(kz2p), cutoff) * &
         (1.0_wp - blendLocal((abs(kGrid) - 0.8_wp * kNyq) / (0.2_wp * kNyq)))
    dFac = 1.0_wp
    if (qFilt .and. cutoff > 0.0_wp) then
      dFac = exp(-h * rate * exp(-0.5_wp * (kz2p / (0.35_wp * cutoff))**2))
    end if

    if (su > 1.0e-14_wp .and. kz2p /= 0.0_wp) then
      if (qDamp) halfDecay = exp(-0.5_wp * h * dampRate)
      nSub = cnSubsteps(h, kz2p, drMin, nFixedSub)
      do im = 1_ip, nModes
        mAbs = abs(modeIndexToM(im, mMax))
        if (qDamp) slab(:, im) = halfDecay * slab(:, im)
        uWork = slab(:, im)
        call cnStepRadial(uWork, subAll(:, mAbs), diagAll(:, mAbs), &
                          supAll(:, mAbs), nr, h, kz2p, nSub)
        slab(:, im) = dFac * ((1.0_wp - su) * slab(:, im) + su * uWork)
        if (qDamp) slab(:, im) = halfDecay * slab(:, im)
      end do
    else
      if (qDamp) then
        fullDecay = dFac * exp(-h * dampRate)
        do im = 1_ip, nModes
          slab(:, im) = fullDecay * slab(:, im)
        end do
      else if (dFac /= 1.0_wp) then
        slab = slab * dFac
      end if
    end if

  end subroutine applyRadialSlice


!> Local pure copies of LocalDiff's C-infinity blend and erf window so
!> RadialGrid stays free of circular module dependencies with LocalDiff.

  elemental real(kind=wp) function blendLocal(t)

    real(kind=wp), intent(in) :: t
    real(kind=wp) :: u, a, b

    u = min(max(t, 0.0_wp), 1.0_wp)
    a = 0.0_wp
    b = 0.0_wp
    if (u > 0.0_wp) a = exp(-1.0_wp / u)
    if (u < 1.0_wp) b = exp(-1.0_wp / (1.0_wp - u))
    blendLocal = a / (a + b)

  end function blendLocal


  elemental real(kind=wp) function smoothWindowLocal(k, cutoff)

    real(kind=wp), intent(in) :: k, cutoff

    if (cutoff <= 0.0_wp) then
      smoothWindowLocal = merge(1.0_wp, 0.0_wp, k > 0.0_wp)
      return
    end if
    smoothWindowLocal = 0.5_wp * (1.0_wp + erf((k - cutoff) / (cutoff / 3.0_wp)))

  end function smoothWindowLocal


!> Project a centered 2D Gaussian transverse envelope
!>   g(x, y) = exp(-x^2 / (2 sigX^2) - y^2 / (2 sigY^2))
!> onto azimuthal Fourier modes m = -mMax .. +mMax at radial cell centers.
!>
!> For axisymmetric seeds (sigX == sigY), only m = 0 is populated analytically.
!> For elliptical seeds (sigX /= sigY), trapezoidal quadrature in phi is
!> spectrally accurate for smooth periodic functions and populates even modes
!> (m = 0, +-2, ...). Since g(r, phi) is even in phi, the mode coefficients
!> are purely real.

  pure subroutine projectGaussianSeedRadial(rCenters, nr, mMax, sigX, sigY, envMode)

    real(kind=wp), intent(in) :: rCenters(nr), sigX, sigY
    integer(kind=ip), intent(in) :: nr, mMax
    real(kind=wp), intent(out) :: envMode(nr, 2*mMax + 1)

    integer(kind=ip) :: ir, im, iphi, m, nPhi, nModes
    real(kind=wp) :: inv2sx2, inv2sy2, r2, phi, dphi, gVal, cPhi, sPhi, wPhi

    nModes = 2_ip * mMax + 1_ip
    envMode = 0.0_wp

    if (sigX <= 0.0_wp .or. sigY <= 0.0_wp) return

    if (abs(sigX - sigY) <= 1.0e-14_wp * max(sigX, sigY)) then
      im = mToModeIndex(0_ip, mMax)
      inv2sx2 = 0.5_wp / (sigX * sigX)
      do ir = 1_ip, nr
        envMode(ir, im) = exp(-rCenters(ir)**2 * inv2sx2)
      end do
      return
    end if

    nPhi = max(64_ip, 8_ip * mMax + 16_ip)
    dphi = 2.0_wp * pi / real(nPhi, kind=wp)
    wPhi = 1.0_wp / real(nPhi, kind=wp)
    inv2sx2 = 0.5_wp / (sigX * sigX)
    inv2sy2 = 0.5_wp / (sigY * sigY)

    do ir = 1_ip, nr
      r2 = rCenters(ir)**2
      do iphi = 0_ip, nPhi - 1_ip
        phi = real(iphi, kind=wp) * dphi
        cPhi = cos(phi)
        sPhi = sin(phi)
        gVal = exp(-r2 * (cPhi * cPhi * inv2sx2 + sPhi * sPhi * inv2sy2)) * wPhi
        do im = 1_ip, nModes
          m = modeIndexToM(im, mMax)
          envMode(ir, im) = envMode(ir, im) + gVal * cos(real(m, kind=wp) * phi)
        end do
      end do
    end do

  end subroutine projectGaussianSeedRadial


!> Compute transverse-integrated power for one z2 slice using Parseval's
!> theorem:
!>   P = sum_{m=-M}^{M} sum_{j=1}^{nr} A_cell(j) * (Re(A_{m,j})^2 + Im(A_{m,j})^2).
!> Optionally also returns the power in each azimuthal mode im = 1 .. nModes.

  pure subroutine radialSlicePower(rSlice, iSlice, rArea, nr, nModes, totPower, modePower)

    real(kind=wp), intent(in) :: rSlice(nr, nModes), iSlice(nr, nModes), rArea(nr)
    integer(kind=ip), intent(in) :: nr, nModes
    real(kind=wp), intent(out) :: totPower
    real(kind=wp), intent(out), optional :: modePower(nModes)

    integer(kind=ip) :: ir, im
    real(kind=wp) :: pm

    totPower = 0.0_wp
    do im = 1_ip, nModes
      pm = 0.0_wp
      do ir = 1_ip, nr
        pm = pm + rArea(ir) * (rSlice(ir, im)**2 + iSlice(ir, im)**2)
      end do
      if (present(modePower)) modePower(im) = pm
      totPower = totPower + pm
    end do

  end subroutine radialSlicePower

end module RadialGrid
