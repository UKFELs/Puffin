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
use transforms, only: tr_time_s, tr_time_e, Afftw, transform, tTransInfo_G, pi
use masks, only: getmask, getz2mask
use Globals, only: NX_G, NBX_G, NY_G, NBY_G, NZ2_G, NBZ2_G, sLengthOfElmX_G, sLengthOfElmY_G, &
  sLengthOfElmZ2_G, seedend, kx_G, ky_G, kz2_loc_G, sBeta_G, sfilt, fieldMesh, iPeriodic, &
  sperwaves_G, sElZ2_G, ffact, sStep, ioutInfo_G, qFilter
use IO, only: tErrorLog_G, log_error
use parafield, only: redist2fftwlt, redistbackfft
use GlobalTypes, only: tSimulationContext
use averaging, only: getAvgCarrierKz2
use ParallelSetUp, only: Get_time
use mpi, only: MPI_ALLREDUCE, MPI_COMM_WORLD, MPI_DOUBLE_PRECISION, MPI_MAX

use, intrinsic :: iso_c_binding, only: C_DOUBLE_COMPLEX

implicit none (type, external)
private

public :: diffractim, IP, tProcInfo_G, WP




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

subroutine multiplyexp(h, kz2Carrier, qOK)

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

  integer(kind=ip) :: ntrh, ix, iy, iz
  real(kind=wp) :: kz2Carrier
  logical :: qOKL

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


!  sA_local = 0.0_wp
  ntrh = NX_G * NY_G

  do iz = 1, tTransInfo_G%loc_nz2
    do iy = 1, NY_G
      do ix = 1, NX_G

        Afftw(ix,iy,iz) = CMPLX(sAr(ix + nx_g*(iy-1) + ntrh*(iz-1)), &
                     sAi(ix + nx_g*(iy-1) + ntrh*(iz-1)), C_DOUBLE_COMPLEX)

      end do
    end do
  end do

  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," assigning data took... ", tr_time_e-tr_time_s
  end if

  call Transform(tTransInfo_G%fplan, &
       Afftw, &
       qOKL)


  call Get_time(tr_time_e)  ! ...timing info

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," forward transform took... ", tr_time_e-tr_time_s
  end if

!    Multiply field by the exp factor to obtain A(kx,ky,kz2,zbar+h)

  call MultiplyExp(h, kz2Carrier, qOKL)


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

  call AbsorptionStep(Afftw, sAr, sAi, h, kz2Carrier, ffact)

  call Get_time(tr_time_e)

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 2)) then
    print*," absorption step took... ", tr_time_e-tr_time_s
  end if


!      assign data back to real and imag parts for integration
!                        through undulator

  do iz = 1, tTransInfo_G%loc_nz2
    do iy = 1, NY_G
      do ix = 1, NX_G

        sAr(ix + nx_g*(iy-1) + ntrh*(iz-1)) = real(Afftw(ix,iy,iz), kind=wp)
        sAi(ix + nx_g*(iy-1) + ntrh*(iz-1)) = aimag(Afftw(ix,iy,iz))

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
! normally, -h/2rho for band h in averaged mode. See multiplyexp.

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
