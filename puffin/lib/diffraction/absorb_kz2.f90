! ###############################################
! Copyright 2027, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause
! ###############################################

!> @brief
!> PROTOTYPE (qAbsorbKz2, UKFELs/Puffin#201): transverse boundary absorber
!> applied one kz2 plane at a time.
!>
!> AbsorptionStep damps the field held in the boundary layer by
!>   D = exp(-h sBeta (|kx| + |ky|) / sqrt(2 |kz2|)),
!> so the damping depends on angle and on frequency, but it needs a second pair
!> of global 3D FFTs. AbsorbRealSpace needs none, but damps all light at one
!> rate. Here D keeps its full dependence without a second z2 transform: on a
!> periodic mesh the layer's mask m depends only on x and y, so it can be
!> applied while the field is still in kz2, and only x and y are transformed:
!>   A' = A - sqrt(m) F_xy^-1 (1 - D) F_xy sqrt(m) A,   for each kz2.
!>
!> m says where the field is absorbed, and D how strongly each mode is. With
!> 0 <= m <= 1 and 0 <= D <= 1 the operator subtracted is Hermitian with
!> eigenvalues in [0, 1], so the step can never increase the field energy. That
!> holds for any kz2 dependence, and so for blended local slabs (qDiffBlend)
!> too. AbsorptionStep applies m once instead of sqrt(m) twice, which is not
!> symmetric: same physics, but not the same operator. The damped layer field
!> it adds back also spreads into the interior, where m = 0; here the second
!> sqrt(m) leaves the interior untouched.
!>
!> A temporal mesh has an absorbing layer at one end of z2 as well, which makes
!> the mask depend on z2. That is not handled here: chkAbsorbKz2 rejects it.

module AbsorbKz2

use puffin_kinds, only: WP, IP
use puffin_constants, only: pi
use puffin_fftw3, only: fftw_alloc_complex, fftw_free, fftw_plan_dft_2d, fftw_execute_dft, &
  fftw_destroy_plan, FFTW_FORWARD, FFTW_BACKWARD, FFTW_MEASURE, FFTW_ESTIMATE
use masks, only: getMask

use, intrinsic :: iso_c_binding, only: C_DOUBLE_COMPLEX, C_PTR, C_SIZE_T, C_INT, c_f_pointer

implicit none (type, external)
private

public :: initAbsorbKz2, endAbsorbKz2, absorbPlane, toKPlane, absorbKEff, absorbDamping, smoothStep

logical, save :: qInit = .false.
integer(kind=ip), save :: nxA, nyA
real(kind=wp), save :: betaA

! Work plane for the 2D transforms, aligned by FFTW

type(C_PTR), save :: cplane, planF, planB
complex(C_DOUBLE_COMPLEX), pointer, save :: P(:,:) => null()

! sqrt of the mask, the modes' |kx|, |ky|, and a scratch plane

real(kind=wp), allocatable, save :: rootM(:,:), akx(:), aky(:), ex(:), ey(:)
complex(C_DOUBLE_COMPLEX), allocatable, save :: Akeep(:,:)

contains


!> C-infinity 0 -> 1 step of t over [0, 1].

elemental real(kind=wp) function smoothStep(t)

  real(kind=wp), intent(in) :: t
  real(kind=wp) :: u, a, b

  u = min(max(t, 0.0_wp), 1.0_wp)
  a = 0.0_wp; b = 0.0_wp
  if (u > 0.0_wp) a = exp(-1.0_wp / u)
  if (u < 1.0_wp) b = exp(-1.0_wp / (1.0_wp - u))
  smoothStep = a / (a + b)

end function smoothStep


!> The |kz2| that sets the damping of a mode of physical z2 wavenumber kz2p.
!>
!> It is |kz2p| wherever the field is diffracted. It departs from it in two
!> places that carry no physical field, only to keep the damping smooth in kz2
!> and so its z2 kernel inside the halo of a z2-local block:
!> - below the high-pass cutoff it levels off at cutoff/2, where 1/sqrt|kz2|
!>   would otherwise be singular. At 1, 2 and 3 cutoffs it is high by 1.5%,
!>   0.1% and 0.02%, and the damping rate is low by half of that.
!> - in averaged mode, where the stored field is an envelope and kz2p is offset
!>   by kz2Carrier, the two edges of the envelope's mesh stand for different
!>   physical wavenumbers. It goes over to the carrier's from 0.8 to 1.0 of the
!>   Nyquist wavenumber, so that they meet. (As diffTransfer's taper does.)
!>
!> @param[in] kz2p Physical z2 wavenumber of the mode
!> @param[in] kGrid Its stored one (they differ only in averaged mode)
!> @param[in] kNyq z2 Nyquist wavenumber of the mesh
!> @param[in] cutoff High-pass cutoff in kz2

elemental real(kind=wp) function absorbKEff(kz2p, kGrid, kNyq, cutoff)

  real(kind=wp), intent(in) :: kz2p, kGrid, kNyq, cutoff
  real(kind=wp) :: kCar, t

  absorbKEff = level(kz2p)
  kCar = kz2p - kGrid
  if (kCar /= 0.0_wp) then
    t = smoothStep((abs(kGrid) - 0.8_wp * kNyq) / (0.2_wp * kNyq))
    absorbKEff = absorbKEff + t * (level(kCar) - absorbKEff)
  end if

contains

  pure real(kind=wp) function level(k)
    real(kind=wp), intent(in) :: k
    level = sqrt(hypot(k**2, (0.5_wp * cutoff)**2))
  end function level

end function absorbKEff


!> Damping factor over a step h of a mode with |k| along one transverse axis;
!> a mode's whole factor is the product of its x and y ones. kEff = 0 is the
!> zero-frequency mode of a mesh with no cutoff, left alone as AbsorptionStep
!> does.

elemental real(kind=wp) function absorbDamping(h, beta, ak, kEff)

  real(kind=wp), intent(in) :: h, beta, ak, kEff

  absorbDamping = 1.0_wp
  if (kEff > 0.0_wp) absorbDamping = exp(-h * beta * ak / sqrt(2.0_wp * kEff))

end function absorbDamping


!> Set up the mask and the transverse transforms. Does nothing if already done.

subroutine initAbsorbKz2(nx, ny, dx, dy, nbx, nby, beta, kx, ky, qMeasure)

  integer(kind=ip), intent(in) :: nx, ny, nbx, nby
  real(kind=wp), intent(in) :: dx, dy, beta
  real(kind=wp), intent(in) :: kx(:), ky(:)
  logical, intent(in) :: qMeasure

  real(kind=wp) :: mask(nx*ny)
  integer :: flag

  if (qInit) return

  nxA = nx; nyA = ny; betaA = beta

  call getMask(nx, ny, dx, dy, nbx, nby, mask)
  rootM = sqrt(min(max(reshape(mask, [nx, ny]), 0.0_wp), 1.0_wp))

  akx = abs(kx)
  aky = abs(ky)
  allocate(Akeep(nx, ny), ex(nx), ey(ny))

  cplane = fftw_alloc_complex(int(nx * ny, C_SIZE_T))
  call c_f_pointer(cplane, P, [nx, ny])
  flag = merge(FFTW_MEASURE, FFTW_ESTIMATE, qMeasure)
  planF = fftw_plan_dft_2d(int(ny, C_INT), int(nx, C_INT), P, P, FFTW_FORWARD, flag)
  planB = fftw_plan_dft_2d(int(ny, C_INT), int(nx, C_INT), P, P, FFTW_BACKWARD, flag)

  qInit = .true.

end subroutine initAbsorbKz2


subroutine endAbsorbKz2()

  if (.not. qInit) return
  call fftw_destroy_plan(planF)
  call fftw_destroy_plan(planB)
  call fftw_free(cplane)
  nullify(P)
  deallocate(rootM, akx, aky, ex, ey, Akeep)
  qInit = .false.

end subroutine endAbsorbKz2


!> Transform one kz2 plane from (kx, ky) to (x, y), and absorb over a step h in
!> the boundary layer. The inverse transform is not normalised, as FFTW's are
!> not: the caller divides by nx ny along with the z2 length.

subroutine absorbPlane(A, h, kEff)

  complex(C_DOUBLE_COMPLEX), intent(inout) :: A(:,:)
  real(kind=wp), intent(in) :: h, kEff

  integer(kind=ip) :: ix, iy
  real(kind=wp) :: rn

  P(:,:) = A
  call fftw_execute_dft(planB, P, P)
  Akeep(:,:) = P

  P(:,:) = rootM * P
  call fftw_execute_dft(planF, P, P)

  ex(:) = absorbDamping(h, betaA, akx, kEff)
  ey(:) = absorbDamping(h, betaA, aky, kEff)
  rn = 1.0_wp / real(nxA * nyA, kind=wp)
  do iy = 1, nyA
    do ix = 1, nxA
      P(ix, iy) = rn * (1.0_wp - ex(ix) * ey(iy)) * P(ix, iy)
    end do
  end do

  call fftw_execute_dft(planB, P, P)
  A(:,:) = Akeep - rootM * P

end subroutine absorbPlane


!> Take a plane absorbPlane has left in (x, y) back to (kx, ky), normalised, for
!> the global path, whose inverse transform is 3D.

subroutine toKPlane(A)

  complex(C_DOUBLE_COMPLEX), intent(inout) :: A(:,:)

  P(:,:) = A
  call fftw_execute_dft(planF, P, P)
  A(:,:) = P / real(nxA * nyA, kind=wp)

end subroutine toKPlane

end module AbsorbKz2
