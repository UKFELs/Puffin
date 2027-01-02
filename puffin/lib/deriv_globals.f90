! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Module defining shared (global) variables used in Puffin

module Globals

use puffin_kinds, only: WP, IPL, IP, IPN
use ArrayFunctions, only: nFieldEquations_CG, nElectronEquations_CG, cArraySegment
use initDataType, only: cInitData

use puffin_constants, only: c, iY_CG, iPX_CG, pi, iPY_CG, iGam_CG, iZ2_CG, q_e, iX_CG
implicit none (type, external)
private

public :: ata_G, c, chic_disp, chic_slip, chic_zbar, cmd_call_G, dadz_w, delmz, delta_G, diffStep, &
           drift_zbar, dz2_I_G, enmod_mag, enmod_wavenum, fdispls, ffact, fieldMesh, fillFact_G, &
           frecvs, fx_G, fy_G, gExtEj_G, iCount, iFieldSeedType_G, iGam_CG, iGenHom_G, &
           iAvgHarmonics_G, iGloNumElectrons_G, iInputType_G, iIntWriteNthSteps, &
           iNodesPerElement_G, &
           iNumberElectrons_G, iNumberNodes_G, ioutInfo_G, iPeriodic, iPX_CG, iPY_CG, iReadDist_G, &
           iReadH5_G, iReadH5Field_G, iReadMASP_G, iRedistStp_G, iRedNodesX_G, iRedNodesY_G, &
           iSimpleSeed_G, iStep, iTemporal, iUndEnd_G, iUndMain_G, iUndPlace_G, iUndStart_G, &
           iWriteNthSteps, iX_CG, iY_CG, iZ2_CG, kbnx_arr, kbny_arr, kx_G, kx_und_G, ky_G, &
           ky_und_G, kz2_loc_G, mf, ModCount, ModNum, nAvgHarmMax_CG, NBX_G, NBY_G, NBZ2_G, &
           npk_bar_G, npts_I_G, NR_G, nModes_G, nspinDR, iMaxAzimMode_G, iRadialCoreNodes_G, &
           iRadialBoundNodes_G, iRadialDiffMethod_G, iRadialCNSubsteps_G, &
           nseqparts_G, nspinDX, nspinDY, nSteps, nSteps_arr, ntrnds_G, ntrndsi_G, numOfChics, &
           numOfDrifts, numOfModulations, numOfQuads, numOfUnds, NX_G, NY_G, NZ2_G, outnodex_G, &
           outnodey_G, pi, procelectrons_G, q_e, qDiffraction_G, qDump_G, qDumpEnd_G, &
           qElectronFieldCoupling_G, qElectronsEvolve_G, qEquiXY_G, qFieldEvolve_G, qFilter, &
           qAbsorbRealSpace, qAbsorbFused, qAbsorbKz2, qSmoothFilter, qDiffLocal, qDiffBlend, &
           sFiltDamp, iDiffHalo, &
           qFixCharge_G, qFMesh_G, qFocussing_G, qhdf5_G, qInitWrLat_G, qMatchS_G, qMod_G, &
           qAveraged_G, qOneD_G, qRadial_G, qResume, qResume_G, &
           qRndEj_G, qRndFj_G, qscaled_G, qsdds_G, &
           quad_fx, quad_fy, qUndEnds_G, qUseEmit_G, qWrite, r_area_G, r_c_G, r_dr_G, r_f_G, &
           r_mask_G, s_chi_bar_G, s_Normalised_chi_G, &
           sBeta_G, seedend, sElGam_G, sElPX_G, sElPY_G, sElX_G, sElY_G, sElZ2_G, sfilt, &
           sFModelLengthR_G, sRadialDr0_G, sRadialStretch_G, &
           sFocusfactor_G, sFocusfactor_save_G, sKBeta_G, sKBetaX_G, sKBetaXSF_G, sKBetaY_G, &
           sKBetaYSF_G, sLambdarPerCell_G, sLengthOfElmX_G, sLengthOfElmY_G, sLengthOfElmZ2_G, &
           sMNum_G, sperwaves_G, &
           sRedistLen_G, sSigEj_G, sSigFj_G, sStep, sStepSize, start_step, sZFE, sZFS, sZlSt_G, &
           tapers, tArrayA, tArrayE, tArrayZ, time1, time2, tInitData_G, totUndLineLength, &
           TrLdMeth_G, ux_arr, uy_arr, WP, x_ax_G, y_ax_G, zBFile_G, zFileName_G, zMod, zSFile_G, &
           zundtype_arr, zUndType_G



!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! field vars

integer(kind=ip) :: NX_G, NBX_G
integer(kind=ip) :: NY_G, NBY_G
integer(kind=ip) :: NZ2_G, NBZ2_G
integer(kind=ip) :: ntrnds_G, ntrndsi_G

integer(kind=ip) :: nspinDX, nspinDY

real(kind=wp)    :: sLengthOfElmX_G
real(kind=wp)    :: sLengthOfElmY_G
real(kind=wp)    :: sLengthOfElmZ2_G



integer(kind=ip) :: iRedNodesX_G
integer(kind=ip) :: iRedNodesY_G
integer(kind=ip) :: outnodex_G,outnodey_G

integer(kind=ip) :: iNodesPerElement_G

integer(kind=ipn) :: iNumberNodes_G

integer(kind=ip) :: seedend

real(kind=wp), allocatable :: kx_G(:)
real(kind=wp), allocatable :: ky_G(:)
real(kind=wp), allocatable :: kz2_loc_G(:)

real(kind=wp) :: sBeta_G    ! Absorption coefficient

real(kind=wp)  :: sfilt   ! Frequency cutoff for high pass filter, in units
                          ! of f_z2 = Lenz2 * ffrac / lamda_rz2

integer(kind=ip) :: fieldMesh
integer(kind=ip), parameter :: iTemporal = 0_ip
integer(kind=ip), parameter :: iPeriodic = 1_ip
real(kind=wp) :: sperwaves_G

real(kind=wp) :: delta_G  ! Volume of field element (dx * dy * dz2)



real(kind=wp) :: sMNum_G


real(kind=wp), allocatable :: x_ax_G(:), y_ax_G(:) ! x and y axis for field integration

!   ---   For rounded edge seed field   ---   !

logical, allocatable :: qRndFj_G(:)  ! Rounding edges of flat top seed?

real(kind=wp), allocatable :: sSigFj_G(:) ! sigma of gaussian tail off
                                          ! for flat top seed

logical, allocatable :: qMatchS_G(:)
logical :: qFMesh_G

integer(kind=ip) :: nseqparts_G
logical :: qEquiXY_G
logical :: qFixCharge_G
logical :: qUseEmit_G

integer(kind=ip) :: npts_I_G    !  Specifying mesh 4 current calculation

real(kind=wp) :: dz2_I_G

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! electron vars

real(kind=wp), allocatable     :: s_chi_bar_G(:)
real(kind=wp), allocatable     :: s_Normalised_chi_G(:)

integer(kind=ipl), allocatable  :: procelectrons_G(:)

integer(kind=ipl) :: iNumberElectrons_G
integer(kind=ipl) :: iGloNumElectrons_G

real(kind=wp) :: npk_bar_G  ! peak electron number density
                            ! in the scaled xbar, ybar and z2bar
                            ! dimensions

real(kind=wp) :: fillFact_G, ata_G

!   ---   For rounded edge beam   ---   !

logical, allocatable :: qRndEj_G(:)
real(kind=wp), allocatable :: sSigEj_G(:)
real(kind=wp), parameter :: gExtEj_G = 7.5_wp

!  --- Read particle set algorithms ---
integer(kind=ip) :: iInputType_G
integer(kind=ip), parameter :: iGenHom_G = 1_ip
integer(kind=ip), parameter :: iReadDist_G = 2_ip
integer(kind=ip), parameter :: iReadMASP_G = 3_ip
integer(kind=ip), parameter :: iReadH5_G = 4_ip

! --- Reading field algorithms
integer(kind=ip) :: iFieldSeedType_G
integer(kind=ip), parameter :: iSimpleSeed_G = 1_ip
integer(kind=ip), parameter :: iReadH5Field_G = 2_ip

! Electron macroparticle phase space coordinates

real(kind=wp), allocatable     :: sElX_G(:)
real(kind=wp), allocatable     :: sElY_G(:)
real(kind=wp), allocatable     :: sElZ2_G(:)
real(kind=wp), allocatable     :: sElPX_G(:)
real(kind=wp), allocatable     :: sElPY_G(:)
real(kind=wp), allocatable     :: sElGam_G(:)


integer(kind=ip) :: TrLdMeth_G



real(kind=wp), allocatable     :: dadz_w(:)




! For recording the INTERACTION zbar only - the distance
! with no drifts

real(kind=wp) :: sZlSt_G


! For restarting from a previous run


type(cInitData) :: tInitData_G

! Temporary intermediate arrays for RK4

! *t is 'temp', for intermediate stages of RK4
! d*t and d*m are temp intermediate d/dz of each variable


! allocate with size iNumberElectrons_G



!real(kind=wp), allocatable :: dxm(:), dxt(:), xt(:)
!real(kind=wp), allocatable :: dym(:), dyt(:), yt(:)
!real(kind=wp), allocatable :: dpxm(:), dpxt(:), pxt(:)
!real(kind=wp), allocatable :: dpym(:), dpyt(:), pyt(:)
!real(kind=wp), allocatable :: dz2m(:), dz2t(:), z2t(:)
!real(kind=wp), allocatable :: dpz2m(:), dpz2t(:), pz2t(:)



!real(kind=wp), allocatable :: dAm(:), dAt(:), A_localt(:)



!real(kind=wp), allocatable :: dxdz(:), dydz(:), dz2dz(:), dpxdz(:), dpydz(:), dpz2dz(:)
!real(kind=wp), allocatable :: dAdz(:)




!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Wiggler vars



real(kind=wp)    :: sKBeta_G
real(kind=wp)    :: sFocusfactor_G
real(kind=wp)    :: sFocusfactor_save_G
real(kind=wp)    :: fx_G, fy_G





character(32_IP) :: zUndType_G     ! Selects undulator type

real(kind=wp) :: kx_und_G, ky_und_G    ! kx and ky for 3D undulator B-field variation

real(kind=wp) :: sKBetaX_G, sKBetaY_G

real(kind=wp) :: sKBetaXSF_G, sKBetaYSF_G




! ****************************************************
! ****************************************************
!     For lattice element type 'undulator'

real(kind=wp), allocatable    :: zMod(:), mf(:), delmz(:), tapers(:), &
                                 ux_arr(:), uy_arr(:), &
                                 kbnx_arr(:), kbny_arr(:)


character(32_ip), allocatable :: zundtype_arr(:)

integer(kind=ip), allocatable :: nSteps_arr(:)



! ****************************************************
! ****************************************************
!     For lattice element type 'chicane'

real(kind=wp), allocatable    :: chic_zbar(:), chic_slip(:), &
                                 chic_disp(:)


! ****************************************************
! ****************************************************
!     For lattice element type 'drift'


real(kind=wp), allocatable    :: drift_zbar(:)



! ****************************************************
! ****************************************************
!     For lattice element type 'modulation'


real(kind=wp), allocatable    :: enmod_wavenum(:), enmod_mag(:)



! ****************************************************
! ****************************************************
!     For lattice element type 'quadrupole'


real(kind=wp), allocatable    :: quad_fx(:), quad_fy(:)


!     End module specific array definitions
! ****************************************************
! ****************************************************





integer(kind=ip) :: numOfUnds, numOfChics, numOfDrifts, numOfModulations, numOfQuads



integer(kind=ip)    :: ModNum, ModCount   !  Number of modules and module counter





logical :: qUndEnds_G     ! If modelling undulator ends

logical :: qhdf5_G, qsdds_G  ! Switches for data output file formats

real(kind=wp) :: sZFS, sZFE  ! Markers for wiggler ends

! Indicates which part of the wiggler we're in -
! i.e. start, middle or end

integer(kind=ip) :: iUndPlace_G
integer(kind=ip), parameter :: iUndStart_G = 1_ip, &
                               iUndEnd_G = 2_ip, &
                               iUndMain_G = 0_ip

real(kind=wp)  :: diffStep ! Stepsize in zbar used for diffraction

real(kind=wp)  :: ffact    ! Scaling factor for fourier transforms
                           ! (= nnodesX * nnodesY * nnodesz2)






!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Integration

integer(kind=ip) :: iCount, iStep, start_step
real(kind=wp)    :: sStep, sStepSize
integer(kind=ip) :: nSteps

real(kind=wp)   :: time1, time2 !!!FOR DEBUGGING!!!


real(kind=wp) :: sRedistLen_G
integer(kind=ip) :: iRedistStp_G

real(kind=wp) :: totUndLineLength

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Data writing



! Type arrays describing electron, field and z output files,
! respectively

TYPE(cArraySegment), save :: tArrayE(nElectronEquations_CG)
TYPE(cArraySegment), save :: tArrayA(nFieldEquations_CG)
TYPE(cArraySegment), save :: tArrayZ

integer(kind=ip) :: iWriteNthSteps, iIntWriteNthSteps


character(132_ip) :: cmd_call_G
character(1024_ip) :: zFileName_G, zBFile_G, zSFile_G
integer(kind=ip) :: ioutInfo_G

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Parallel Vars

! These describe the displacement of data across MPI processes (see
! MPI dcumentation, e.g. inputs of MPI_ALLGATHERV)...



! ...for the full field, when split according to FFTW...

integer(kind=ip), allocatable :: frecvs(:), fdispls(:)


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Flags



logical   ::  qElectronsEvolve_G ! Integrate electron equations?

logical   ::  qFieldEvolve_G     ! Integrate field equations?

logical   ::  qElectronFieldCoupling_G  ! Electron-field coupling?

logical   ::  qDiffraction_G     ! Model diffraction?

logical   ::  qFocussing_G       ! Provide Focusing for electron beam?

logical   ::  qFilter            ! High pass filter for radiation field
                                 ! during diffraction? If not, the frequencies
                                 ! below the cutoff are simply not diffracted.

logical   ::  qAbsorbRealSpace   ! Absorb at the mesh boundary with a local
                                 ! real-space damping instead of the spectral
                                 ! AbsorptionStep (which costs a second FFT pair)

logical   ::  qAbsorbFused       ! Spectral boundary absorber done in the same
                                 ! trip to k-space as diffraction: 3 global FFTs
                                 ! per step instead of 4. Absorbs, then diffracts.

logical   ::  qAbsorbKz2         ! Spectral boundary absorber applied to each kz2
                                 ! plane, needing only transverse FFTs, so that
                                 ! qDiffLocal can use it. Periodic mesh only.
                                 ! See absorb_kz2.f90.

logical   ::  qSmoothFilter      ! Replace the hard high-pass cut with a smooth
                                 ! roll-off. Below it the field is not diffracted;
                                 ! with qFilter it is also damped at a rate of
                                 ! sFiltDamp e-folds per undulator period, so the
                                 ! removal does not depend on the step size.

real(kind=wp) :: sFiltDamp       ! e-folds per period for the smooth filter

logical   ::  qDiffLocal         ! Diffract each rank's z2 slab with its own local
                                 ! FFT plus a halo of iDiffHalo nodes each side,
                                 ! instead of the global FFTW-MPI transform

logical   ::  qDiffBlend         ! With qDiffLocal: cross-fade neighbouring slabs
                                 ! over the halo instead of cutting hard between
                                 ! them, so the step cannot amplify the field
integer(kind=ip) :: iDiffHalo    ! halo width for qDiffLocal, in z2 nodes. 0 is
                                 ! automatic: the smooth filter's kernel width
                                 ! (LocalDiff:autoDiffHalo), or global
                                 ! diffraction if that does not fit. At most
                                 ! (mesh - largest slab)/2, and with qDiffBlend
                                 ! half the shortest slab; checked at the first
                                 ! step (LocalDiff:maxDiffHalo)


logical   ::  qAveraged_G        ! Period-averaged (SVEA) mode? The field
                                 ! arrays hold the envelope about the resonant
                                 ! carrier. See averaging.f90. Off by default.

real(kind=wp) :: sLambdarPerCell_G  ! z2 mesh spacing in resonant wavelengths,
                                    ! averaged mode only (replaces
                                    ! nodesPerLambdar there)

integer(kind=ip), parameter :: nAvgHarmMax_CG = 8_ip

integer(kind=ip) :: iAvgHarmonics_G(nAvgHarmMax_CG) = 0_ip
                                    ! Odd harmonics carried in averaged mode
                                    ! as extra field bands, beside the
                                    ! fundamental (avgHarmonics in the input
                                    ! file). Zero entries are unused; all
                                    ! zero, the default, is fundamental only.


logical   ::  qDump_G            ! Dump data in case of crash?

logical   ::  qResume_G          ! Reading from previously crashed runs dump files? (REDUNDANT)


logical   ::  qMod_G  ! Using undulator modules and chicanes?

! Reading from previously crashed runs dump files? (ACTUALLY IN USE!!)
logical   ::  qResume

logical   ::  qWrite             ! Write data?

logical   ::  qOneD_G

! Cylindrical / radial (r, m) transverse grid (UKFELs/Puffin#202). Off by default.
logical   ::  qRadial_G = .false.
integer(kind=ip) :: NR_G = 64_ip             !< Number of radial cells
integer(kind=ip) :: iMaxAzimMode_G = 0_ip    !< Max azimuthal mode M (m = -M .. +M)
integer(kind=ip) :: nModes_G = 1_ip          !< Number of azimuthal modes = 2*M + 1
integer(kind=ip) :: nspinDR = -1_ip          !< Inner active radial cells for RK4
integer(kind=ip) :: iRadialCoreNodes_G = -1_ip   !< Uniform-spacing core cells
integer(kind=ip) :: iRadialBoundNodes_G = 16_ip  !< Outer radial absorbing layer cells
integer(kind=ip) :: iRadialDiffMethod_G = 1_ip   !< 1 = Crank-Nicolson, 2 = DHT (scaffold)
integer(kind=ip) :: iRadialCNSubsteps_G = 0_ip   !< 0 = automatic CN sub-stepping, >0 = fixed
real(kind=wp)    :: sFModelLengthR_G = -1.0_wp   !< Outer radius R_max (<=0: 0.5*sFModelLengthX)
real(kind=wp)    :: sRadialStretch_G = 1.0_wp    !< Geometric radial stretch factor (>= 1)
real(kind=wp)    :: sRadialDr0_G = 1.0_wp        !< Core radial cell width dr(1)
real(kind=wp), allocatable :: r_f_G(:)           !< Radial cell faces (0:NR_G)
real(kind=wp), allocatable :: r_c_G(:)           !< Radial cell centers (1:NR_G)
real(kind=wp), allocatable :: r_dr_G(:)          !< Radial cell widths (1:NR_G)
real(kind=wp), allocatable :: r_area_G(:)        !< Annular cell areas 2*pi*r_c*dr (1:NR_G)
real(kind=wp), allocatable :: r_mask_G(:)        !< 1D radial absorbing mask (1:NR_G)

logical   ::  qscaled_G

logical   ::  qInitWrLat_G

logical   ::  qDumpEnd_G

End Module Globals
