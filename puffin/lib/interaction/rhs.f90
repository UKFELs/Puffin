! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Module to calculate d/dz of the field values and electron macroparticle
!> coordinates.

module rhs

use puffin_kinds, only: WP, IP
use ArrayFunctions, only: tErrorLog_G, log_error
use Globals, only: NX_G, NY_G, NZ2_G, ntrndsi_G, nspinDX, nspinDY, sLengthOfElmX_G, &
  sLengthOfElmY_G, sLengthOfElmZ2_G, procelectrons_G, iNumberElectrons_G, qElectronsEvolve_G, &
  qFieldEvolve_G, qElectronFieldCoupling_G, qRadial_G, ntrnds_G
use Equations, only: dgamdz_f, dxdz_f, dydz_f, dz2dz_f, getelecderivs, &
  adjundplace, sInv2rho, sp2, sField4ElecReal, sField4ElecImag, bxu, byu, bzu
use rhs_vars, only: p_nodes, lis_GR
use wigglerVar, only: getalpha
use FiElec1D, only: getinterps_1d, getffelecs_1d, getsource_1d
use FiElec, only: getinteract_3d, getinteract_3d_slope, getinteract_cyl
use gtop2, only: getp2, getp2avg
use averaging, only: tAvgCoupling, getAvgCoupling, getResonantMomentum, &
  getResonantMomentumEven, tAvgFocusing, getAvgFocusCoef, getAvgFocusing
use ParaField, only: tTransInfo_G
use bfields, only: getbfields
use GlobalTypes, only: tUndulator, tFELFrame, tSimulationContext


use Functions, only: tProcInfo_G
implicit none (type, external)
private

public :: getrhs, releaseRhsWork, IP, log_error, sp2, tErrorLog_G, tProcInfo_G, WP

! Averaged mode only - see averaging.f90. sprRes, spiRes hold the resonant
! momenta q_x, q_y of every band (column per field component, x and y of the
! fundamental first, then each harmonic band), which replace spr, spi wherever
! the electrons couple to that component. One array for both the source and
! the energy equation is what keeps the averaged system energy-conserving.
! sdgamC is one component's share of dGamma/dz.
!
! They are work arrays of getrhs, kept here rather than as locals so that they
! persist between calls, as the rhs_vars arrays do. See ensureRhsWork.

real(kind=wp), allocatable :: sprRes(:,:), spiRes(:,:), sdgamC(:)
! Even-harmonic 3D work arrays (allocated only when an even band is carried).
real(kind=wp), allocatable :: q0rEven(:,:), q0iEven(:,:), &
                              q1xrEven(:,:), q1xiEven(:,:), &
                              q1yrEven(:,:), q1yiEven(:,:), &
                              sDriveEven(:)


contains

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Calculate d/dz of radiation field and electron macroparticle coordinates in
!> 6D phase space
!> @param[in] sz zbar
!> @param[in] sAr Real (x) component of A_perp
!> @param[in] sAi Imaginary (-y) component of A_perp
!> @param[in] sx scaled electron x coordinates
!> @param[in] sy scaled electron y coordinates
!> @param[in] sz2 scaled electron z2 coordinates
!> @param[in] spr scaled real (px) p_perp electron coordinates
!> @param[in] spi scaled real (-py) p_perp electron coordinates
!> @param[in] sgam scaled energy (gamma) electron coordinates
!> @param[out] sdx d/dz of scaled electron x coordinates
!> @param[out] sdy d/dz of scaled electron y coordinates
!> @param[out] sdz2 d/dz of scaled electron z2 coordinates
!> @param[out] sdpr d/dz of scaled real (px) p_perp electron coordinates
!> @param[out] sdpi d/dz of scaled real (-py) p_perp electron coordinates
!> @param[out] sdgam d/dz of scaled energy (gamma) electron coordinates
!> @param[out] sDADzr d/dz of real (x) component of A_perp
!> @param[out] sDADzi d/dz of real (-y) component of A_perp
!> @param[out] qOK Error flag
!> @param[in] und Undulator parameters (replaces undulator globals in chain)
!> @param[in] frame FEL frame parameters (replaces physics globals in chain)

  subroutine getrhs(sz, &
                    sAr, sAi, &
                    sx, sy, sz2, &
                    spr, spi, sgam, &
                    sdx, sdy, sdz2, &
                    sdpr, sdpi, sdgam, &
                    sDADzr, sDADzi, &
                    qOK, ctx)

  use rhs_vars, only: dz2

  implicit none (type, external)

!> Inputs %%%
!
! sZ - Propagation distance
! sA - current radiation field vals
! sy - current electron coordinates in all dimensions
!
! Output
! sb  - d/dz of electron phase space positions
! sDADz - RHS of field source term

  real(kind=wp), intent(in) :: sz
  real(kind=wp), contiguous, intent(in) :: sAr(:,:), sAi(:,:)      ! (node, envelope)
  real(kind=wp), contiguous, intent(in)  :: sx(:), sy(:), sz2(:), &
                                            spr(:), spi(:), sgam(:)


  real(kind=wp), contiguous, intent(inout)  :: sdx(:), sdy(:), sdz2(:), &
                                   sdpr(:), sdpi(:), sdgam(:)

  real(kind=wp), contiguous,  intent(inout) :: sDADzr(:,:), sDADzi(:,:)  ! (node, envelope)
  logical, intent(inout) :: qOK
  type(tSimulationContext), intent(inout) :: ctx

  logical :: qOKL

  type(tAvgCoupling) :: cpl
  type(tAvgFocusing) :: foc
  integer(kind=ip) :: ie, ib, ic, ip_e, nWts
  logical :: qHasEven

!     Begin

  qOK = .false.
  qOKL = .false.

!     SETUP AND INITIALISE THE PARTICLE'S POSITION
!     The per-macroparticle work arrays persist between calls, and are only
!     (re)allocated here when their shape has changed. Only the 1D
!     interpolation keeps node indices and weights between getInterps_1D and
!     the gather and scatter; getInteract_3D forms them on the fly, so 3D asks
!     for none (nWts = 0).

  if (tTransInfo_G%qOneD) then
    nWts = 2_ip
  else
    nWts = 0_ip
  end if

  qHasEven = .false.
  if (ctx%flags%period_averaged) then
    if (allocated(ctx%field%band)) then
      qHasEven = any(mod(ctx%field%band%harm, 2_ip) == 0_ip)
    end if
  end if

  call ensureRhsWork(iNumberElectrons_G, nWts, ctx%field%nEnv, &
                     size(sdgam, kind=ip), ctx%flags%period_averaged, qHasEven)

!     Initialise right hand side to zero

  sField4ElecReal = 0.0_WP
  sField4ElecImag = 0.0_WP

  call rhs_tmsavers(sz, ctx%und, ctx%frame)  ! This can be moved later...

!     Adjust undulator tuning

  call getAlpha(sZ, ctx%und)
  call adjUndPlace(sZ, ctx%und)

  if (ctx%flags%period_averaged) then
    call getAvgCoupling(sZ, ctx%und, ctx%frame, cpl)
    call getAvgFocusCoef(sZ, ctx%und, ctx%frame, ctx%flags%focusing, foc)
  end if


!$OMP PARALLEL PRIVATE(ie, ib, ic)

  if (ctx%flags%period_averaged) then
    call getP2Avg(sp2, sgam, spr, spi, ctx%frame%eta, ctx%frame%gamma_ref, &
                  ctx%frame%aw, cpl%pqSq)
    call getResonantMomentum(sZ, sz2, sgam, sp2, ctx%frame%eta, ctx%frame%rho, cpl, &
                             sprRes, spiRes, ctx%field%band)
  else
    call getP2(sp2, sgam, spr, spi, ctx%frame%eta, ctx%frame%gamma_ref, ctx%frame%aw)
  end if




  if (tTransInfo_G%qOneD) then

!$OMP WORKSHARE

    p_nodes = int(sz2 / dz2, kind=ip) + 1_IP - (ctx%field%fz2-1)

!$OMP END WORKSHARE

  end if


! The field arrays carry an envelope index. In 1D, getInterps_1D does the part
! that is shared between envelopes - locating each macroparticle's nodes and
! computing its interpolation weights into rhs_vars - and only the gather and
! scatter are per-envelope, which is why the envelope loop belongs here rather
! than around getrhs. In 3D, getInteract_3D does all three per envelope:
! re-forming 8 weights is cheaper than storing and re-reading them.

  if (tTransInfo_G%qOneD) then
    call getInterps_1D(sz2, ctx%flags, ctx%field)
  end if

  if (ctx%flags%period_averaged) then

!   Averaged mode drives both Cartesian components of every band, each
!   through its own q_c. sField4ElecReal/Imag hold one component's field at a
!   time, so the energy exchange is summed here, component by component,
!   rather than in the electron block below. Skipped with the coupling off, as
!   zeroing the gathered field does on the unaveraged path.

!$OMP WORKSHARE
    sdgam = 0.0_wp
!$OMP END WORKSHARE

    do ie = 1, ctx%field%nEnv

      ib = (ie + 1_ip) / 2_ip

      if (qHasEven) then
        if (mod(ctx%field%band(ib)%harm, 2_ip) == 0_ip) then

!         Even harmonic in 3D: compute (q0, q1x, q1y) once for the band's x
!         and y components, then gather B, dB/dx, dB/dy and scatter the exact
!         transpose per component.

          ic = ie - 2_ip * (ib - 1_ip)
          if (ic == 1_ip) then
            call getResonantMomentumEven(sZ, sz2, spr, spi, sgam, sp2, &
                                         ctx%frame%eta, ctx%frame%rho, cpl, &
                                         ctx%field%band(ib)%harm, &
                                         q0rEven, q0iEven, &
                                         q1xrEven, q1xiEven, &
                                         q1yrEven, q1yiEven)
          end if

          call getInteract_3D_slope(sx, sy, sz2, sAr(:,ie), sAi(:,ie), &
                                    sDADzr(:,ie), sDADzi(:,ie), &
                                    q0rEven(:,ic), q0iEven(:,ic), &
                                    q1xrEven(:,ic), q1xiEven(:,ic), &
                                    q1yrEven(:,ic), q1yiEven(:,ic), &
                                    sDriveEven, sgam, ctx%frame%eta, &
                                    ctx%flags, ctx%field)

          if (qElectronFieldCoupling_G) then
!$OMP DO
            do ip_e = 1_ip, size(sdgam, kind=ip)
              sdgam(ip_e) = sdgam(ip_e) &
                - ctx%frame%rho * (1.0_wp + ctx%frame%eta * sp2(ip_e)) / sgam(ip_e) &
                  * 2.0_wp * sDriveEven(ip_e)
            end do
!$OMP END DO
          end if

          cycle

        end if
      end if

      if (ie > 1) then
!$OMP WORKSHARE
        sField4ElecReal = 0.0_wp
        sField4ElecImag = 0.0_wp
!$OMP END WORKSHARE
      end if

      if (tTransInfo_G%qOneD) then
        if (ctx%flags%parallel_arrays_ok) then
          call getFFelecs_1D(sAr(:,ie), sAi(:,ie))
          call getSource_1D(sDADzr(:,ie), sDADzi(:,ie), sprRes(:,ie), spiRes(:,ie), &
                            sgam, ctx%frame%eta)
        end if
      else if (qRadial_G) then
        call getInteract_Cyl(sx, sy, sz2, sAr(:,ie), sAi(:,ie), &
                             sDADzr(:,ie), sDADzi(:,ie), sprRes(:,ie), spiRes(:,ie), &
                             sgam, ctx%frame%eta, ctx%flags, ctx%field)
      else
        call getInteract_3D(sx, sy, sz2, sAr(:,ie), sAi(:,ie), &
                            sDADzr(:,ie), sDADzi(:,ie), sprRes(:,ie), spiRes(:,ie), &
                            sgam, ctx%frame%eta, ctx%flags, ctx%field)
      end if

      if (qElectronFieldCoupling_G) then
        call dgamdz_f(sx, sy, sz2, sprRes(:,ie), spiRes(:,ie), sgam, &
                      sdgamC, ctx%frame)
!$OMP WORKSHARE
        sdgam = sdgam + sdgamC
!$OMP END WORKSHARE
      end if

    end do

  else

!   Unaveraged: one envelope, the resolved A_perp.

    if (tTransInfo_G%qOneD) then
      if (ctx%flags%parallel_arrays_ok) then
        call getFFelecs_1D(sAr(:,1), sAi(:,1))
        call getSource_1D(sDADzr(:,1), sDADzi(:,1), spr, spi, sgam, ctx%frame%eta)
      end if
    else if (qRadial_G) then
      call getInteract_Cyl(sx, sy, sz2, sAr(:,1), sAi(:,1), sDADzr(:,1), sDADzi(:,1), &
                           spr, spi, sgam, ctx%frame%eta, ctx%flags, ctx%field)
    else
      call getInteract_3D(sx, sy, sz2, sAr(:,1), sAi(:,1), sDADzr(:,1), sDADzi(:,1), &
                          spr, spi, sgam, ctx%frame%eta, ctx%flags, ctx%field)
    end if

  end if



!    IF (ioutside>0) THEN
!       Print*, 'WARNING: ',ioutside,&
!            ' electrons are outside the inner driving core'
!    END IF


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!      Calculate electron d/dz of electron equations - if needed

  if (.not. qElectronFieldCoupling_G) then
    sField4ElecReal = 0.0_WP
    sField4ElecImag = 0.0_WP
  end if


    if (qElectronsEvolve_G) then

        if (.not. ctx%flags%period_averaged) then
          call getBFields(sx, sy, sz, &
                          bxu, byu, bzu, ctx%und, ctx%frame)
        end if

        if (ctx%flags%period_averaged) then

!     z2, x and y

          call dz2dz_f(sx, sy, sz2, spr, spi, sgam, &
                       sdz2)

          call dxdz_f(sx, sy, sz2, spr, spi, sgam, &
                      sdx, ctx%frame)

          call dydz_f(sx, sy, sz2, spr, spi, sgam, &
                      sdy, ctx%frame)

!     Averaged mode: pperp holds only its slow part. The undulator quiver is
!     carried analytically, and the radiation-driven quiver (the A term in
!     dppdz) rotates against the carrier and averages out. What is left is
!     focusing - zero in 1D, where bz = 0 and there is no transverse dynamics,
!     and in 3D the period average of the bz beat against the quiver, plus the
!     strong-focusing channel. See getAvgFocusCoef.

          if (tTransInfo_G%qOneD) then

!$OMP WORKSHARE
            sdpr = 0.0_wp
            sdpi = 0.0_wp
!$OMP END WORKSHARE

          else

            call getAvgFocusing(sx, sy, sgam, sp2, ctx%frame%eta, foc, sdpr, sdpi)

          end if

!     The energy exchange was summed over the field components above.

        else

!     All six coordinates at once - see getElecDerivs.

          call getElecDerivs(spr, spi, sgam, sZ, &
                             sdx, sdy, sdz2, sdpr, sdpi, sdgam, ctx%und, ctx%frame)

        end if

    end if



!$OMP END PARALLEL



!    if (qFieldEvolve_G) then

!     Sum dadz from different MPI processes together

!        call sum2RootArr(sDADz,ReducedNX_G*ReducedNY_G*NZ2_G*2,0)

!     Boundary condition dadz = 0 at head of field

!        if (tProcInfo_G%qRoot) sDADz(1:ReducedNX_G*ReducedNY_G) = 0.0_WP
!        if (tProcInfo_G%qRoot) sDADz(ReducedNX_G*ReducedNY_G*NZ2_G + 1: &
!                                     ReducedNX_G*ReducedNY_G*NZ2_G + &
!                                     ReducedNX_G*ReducedNY_G) = 0.0_WP

        !if (tTransInfo_G%qOneD) then
        !  if (tProcInfo_G%qRoot) sDADz=sDADz !sDADz=6.0_WP*sDADz
        !else
        !   if (tProcInfo_G%qRoot) sDADz=sDADz !216.0_WP/8.0_WP*sDADz
        !end if

!    end if

!     Switch field off

    if (.not. qFieldEvolve_G) then
       sDADzr = 0.0_WP
       sDADzi = 0.0_WP
    end if

!     if electrons not allowed to evolve then

    if (.not. qElectronsEvolve_G) then
       sdpr = 0.0_wp
       sdpi = 0.0_wp
       sdgam = 0.0_wp
       sdx   = 0.0_wp
       sdy   = 0.0_wp
       sdz2 = 0.0_wp
    end if

!     The work arrays are kept for the next call - see ensureRhsWork.

    ! Set the error flag and exit

    qOK = .true.

    goto 2000

    call log_error("Error in rhs:getrhs",tErrorLog_G)
    print*,"Error in rhs:getrhs"
2000 continue

  end subroutine getrhs



!        #########################################


!> @brief
!> Make sure the per-macroparticle work arrays of getrhs exist and have the
!> shape this call needs, allocating them only if they do not.
!>
!> getrhs is called four times per RK4 step. Allocating these on entry and
!> freeing them on exit, as it used to, had the allocator hand the memory back
!> to the kernel and fault it in again on every call, which cost 20-26% of the
!> wall time of a 1D run (UKFELs/Puffin#156). They are now allocated on the
!> first call and reused until the number of local macroparticles changes;
!> deallact_rk4_arrs releases them along with the RK4 workspace.
!>
!> Every array is fully written before it is read within a call, bar
!> sField4ElecReal/Imag, which getFFelecs_1D accumulates into and which getrhs
!> therefore still zeroes on each call. (getInteract_3D writes each in full
!> for every macroparticle it can place, and leaves the zero for one it
!> skips.)
!> @param[in] nElec Number of local macroparticles
!> @param[in] nWts Interpolation weights per macroparticle kept between the
!> interpolation and the gather and scatter: 2 in 1D, none (0) in 3D
!> @param[in] nEnv Number of field envelopes (averaged mode only)
!> @param[in] nGam Size of the caller's dGamma/dz array (averaged mode only)
!> @param[in] qAveraged Whether the averaged-mode arrays are needed
!> @param[in] qHasEven Whether any carried band is an even harmonic (3D only)

subroutine ensureRhsWork(nElec, nWts, nEnv, nGam, qAveraged, qHasEven)

  integer(kind=ip), intent(in) :: nElec, nWts, nEnv, nGam
  logical, intent(in) :: qAveraged, qHasEven

  if (allocated(sp2)) then
    if (size(sp2) /= nElec) call releaseRhsWork()
  end if

  if (allocated(lis_GR)) then
    if ((size(lis_GR, 1) /= nWts) .or. (size(lis_GR, 2) /= nElec)) then
      deallocate(p_nodes, lis_GR)
    end if
  end if

  if (.not. allocated(sp2)) then
    allocate(sp2(nElec), sField4ElecReal(nElec), sField4ElecImag(nElec))
    allocate(bxu(nElec), byu(nElec), bzu(nElec))
  end if

  if ((nWts > 0_ip) .and. (.not. allocated(lis_GR))) then
    allocate(p_nodes(nElec), lis_GR(nWts, nElec))
  end if

  if (qAveraged) then

    if (allocated(sprRes)) then
      if ((size(sprRes, 1) /= nElec) .or. (size(sprRes, 2) /= nEnv) .or. &
          (size(sdgamC) /= nGam)) deallocate(sprRes, spiRes, sdgamC)
    end if

    if (.not. allocated(sprRes)) then
      allocate(sprRes(nElec, nEnv), spiRes(nElec, nEnv), sdgamC(nGam))
    end if

    if (qHasEven) then
      if (allocated(q0rEven)) then
        if (size(q0rEven, 1) /= nElec) then
          deallocate(q0rEven, q0iEven, q1xrEven, q1xiEven, q1yrEven, q1yiEven, sDriveEven)
        end if
      end if
      if (.not. allocated(q0rEven)) then
        allocate(q0rEven(nElec, 2), q0iEven(nElec, 2), &
                 q1xrEven(nElec, 2), q1xiEven(nElec, 2), &
                 q1yrEven(nElec, 2), q1yiEven(nElec, 2), &
                 sDriveEven(nElec))
      end if
    end if

  end if

end subroutine ensureRhsWork


!> @brief
!> Free the work arrays of getrhs. Safe to call when they are not allocated.
!> The next getrhs call allocates them again.

subroutine releaseRhsWork()

  if (allocated(lis_GR)) deallocate(p_nodes, lis_GR)

  if (allocated(sp2)) then
    deallocate(sp2, sField4ElecReal, sField4ElecImag)
    deallocate(bxu, byu, bzu)
  end if

  if (allocated(sprRes)) deallocate(sprRes, spiRes, sdgamC)
  if (allocated(q0rEven)) then
    deallocate(q0rEven, q0iEven, q1xrEven, q1xiEven, q1yrEven, q1yiEven, sDriveEven)
  end if

end subroutine releaseRhsWork


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Initialize data used in the calculation of d/dz of electron beam + radiation
!> field quantities
!> @param[in] sz zbar
!> @param[in] und Undulator parameters
!> @param[in] frame FEL frame parameters

subroutine rhs_tmsavers(sz, und, frame)

use rhs_vars, only: iOutside, retim, ntrans, halfx, halfy, nc, nb, ZOver2rho, salphaSq, &
  sInv2rho, econst, un, dV3, dx, dy, dz2, qoutside, WP

real(kind=wp), intent(in) :: sz
type(tUndulator), intent(in) :: und
type(tFELFrame), intent(in) :: frame

  ioutside=0


!     Define the size of each element

  dx = sLengthOfElmX_G
  dy = sLengthOfElmY_G
  dz2 = sLengthOfElmZ2_G

  dV3 = sLengthOfElmX_G*sLengthOfElmY_G*sLengthOfElmZ2_G


!     Time savers

  sInv2rho    = 1.0_WP/(2.0_WP * frame%rho)

  ZOver2rho   = sz * sInv2rho
  salphaSq    = (2.0_WP * frame%gamma_ref * frame%rho / frame%aw)**2

  un = sqrt(und%fx**2.0_WP + und%fy**2.0_WP)


!     number of transverse nodes

  ntrans = NX_G * NY_G

!     Diff between real and imaginary nodes in the reduced system

  retim = nspinDX*nspinDY*nZ2_G

  econst = frame%aw/(frame%rho*sqrt(2.0_WP*(und%fx**2.0_WP+und%fy**2.0_WP)))

  nc = 2.0_WP*frame%aw**2/(und%fx**2.0_WP + und%fy**2.0_WP)

  nb = 2.0_WP * frame%rho / ((und%fx**2.0_WP+und%fy**2.0_WP)*frame%eta)

  qoutside=.FALSE.
  iOutside=0_IP

!  halfx = ((ReducedNX_G-1) / 2.0_WP) * sLengthOfElmX_G
!  halfy = ((ReducedNY_G-1) / 2.0_WP) * sLengthOfElmY_G

  halfx = ((nspinDX-1) / 2.0_WP) * sLengthOfElmX_G
  halfy = ((nspinDY-1) / 2.0_WP) * sLengthOfElmY_G


end subroutine rhs_tmsavers

end module rhs
