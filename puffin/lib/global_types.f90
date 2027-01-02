! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Module defining derived types to replace global variables in Puffin
!> This replaces the scatter of globals in EDerivGlobals.f90 with structured types

module GlobalTypes

use puffin_kinds, only: WP, IPL, IP
use ArrayFunctions, only: cArraySegment
use initDataType, only: cInitData

use puffin_constants, only: iDiffraction_CG, iX_CG, iZ2_CG, iY_CG
implicit none (type, external)
private

public :: iDiffraction_CG, iX_CG, iY_CG, iZ2_CG, tAvgBand, tElectronCloud, tFELFrame, tFieldMesh, &
           tFieldValues, tIntegrationState, tLatticeElements, tOutputConfig, &
           tRK4Workspace, tSimulationContext, tSimulationFlags, tUndulator


! ============================================================================
! 1. FIELD MESH TYPE - Encapsulates spatial grid and field mesh properties
! ============================================================================
type :: tFieldMesh
    ! Grid dimensions
    integer(kind=ip) :: nx, ny, nz2
    integer(kind=ip) :: nbx, nby, nbz2        ! Ghost/boundary cells

    ! Wavenumbers (allocatable arrays)
    real(kind=wp), allocatable :: kx(:), ky(:), kz2_loc(:)

    ! Element sizes
    real(kind=wp) :: dx, dy, dz2
    real(kind=wp) :: delta        ! Volume element (dx * dy * dz2)

    ! Axis arrays for integration
    real(kind=wp), allocatable :: x_axis(:), y_axis(:)

    ! Mesh properties
    integer(kind=ip) :: nodes_per_element
    integer(kind=ip) :: mesh_type  ! iTemporal or iPeriodic
    real(kind=wp) :: period_waves

    ! State/helper variables for FFT operations
    integer(kind=ip) :: nspin_dx, nspin_dy  ! Derived from dimensions
    integer(kind=ip) :: reduced_nodes_x, reduced_nodes_y
    integer(kind=ip) :: output_node_x, output_node_y

    ! Filtering
    real(kind=wp) :: filter_cutoff_freq    ! sfilt
    integer(kind=ip) :: highpass_filter_gr ! igwr

    ! 1D vs 3D flag
    logical :: is_1d
    logical :: equal_xy_spacing

    ! Cylindrical / radial (r, m) transverse grid (UKFELs/Puffin#202)
    logical :: is_radial = .false.
    integer(kind=ip) :: nr = 0_ip
    integer(kind=ip) :: max_azim_mode = 0_ip
    integer(kind=ip) :: n_modes = 1_ip
    integer(kind=ip) :: radial_diff_method = 1_ip
    real(kind=wp) :: r_max = 0.0_wp
    real(kind=wp) :: radial_stretch = 1.0_wp
    real(kind=wp), allocatable :: r_centers(:), r_faces(:), r_area(:)
end type tFieldMesh

! ============================================================================
! 1a. AVERAGED-MODE BAND - One field band of averaged mode.
!
!     freq and harm answer different questions. freq is where the band's
!     envelope sits: its carrier is exp(-i freq z2/2rho). harm is which
!     harmonic of the electrons' own resonance drives it, and sets the Bessel
!     orders of the coupling, so it has to be a whole number.
!
!     Every band sits exactly on its harmonic for now, freq = harm, and only
!     diffraction reads freq (getAvgCarrierKz2). The coupling still builds the
!     drive phase from harm (getResonantMomentum), and the output records
!     harm, not freq (fieldCompHarmonic). Both have to move to freq before a
!     band can sit off its harmonic (UKFELs/Puffin#155, step A3).
! ============================================================================
type :: tAvgBand
    real(kind=wp) :: freq = 1.0_wp      ! carrier frequency / resonant frequency
    integer(kind=ip) :: harm = 1_ip     ! harmonic coupled through
end type tAvgBand

! ============================================================================
! 1b. FIELD VALUES TYPE - The field data itself, and the decomposition that
!     gives it meaning.
!
!     Sibling to tFieldMesh, not nested in it: tFieldMesh is the global, static
!     grid, identical on every rank and fixed after init. This is the opposite -
!     per-rank, and re-partitioned every step by getLocalFieldIndices.
!
!     The arrays are three spatial regions of the parallel decomposition along
!     z2, each split into real and imaginary parts (Puffin does not use complex):
!
!       z2 ->  [ front ]  [ ------ active ------ ][ buffer ]  [ back ]
!                fr_*       ac_*  (fz2 ... ez2)    (...bz2)     bk_*
!                ffs..ffe                                       ees..eee
!
!     Flat 1D indexing throughout: (iz - fz2)*ntrnds_G + transverse_index.
! ============================================================================
type :: tFieldValues
    ! --- How many field components the arrays below carry ------------------
    ! 1 unaveraged, where the single complex pair (ac_r, ac_i) already means
    ! (A_x, -A_y) and so holds both polarisations. In averaged mode a complex
    ! pair is one envelope of one polarisation state, so polarisation needs a
    ! component per linear axis: nComp = 2, component 1 = x, component 2 = y.
    ! Averaged mode can also carry odd harmonics, one more (x, y) pair each -
    ! see band. Set once at setup; every allocation below uses it.
    integer(kind=ip) :: nComp = 1_ip

    ! How many of those components are independently driven - integrated with
    ! their own source. Equal to nComp in both modes: unaveraged the single
    ! pair, averaged both Cartesian envelopes of every band, each with its own
    ! coupling (see averaging.f90). Kept separate from nComp so that a component derived at
    ! output time, rather than integrated, can be added without counting it in
    ! the field's energy: anything totalling a quantity over the field sums to
    ! nEnv - see gPowerP.
    integer(kind=ip) :: nEnv = 1_ip

    ! Averaged mode only: the bands carried. Band b is the Cartesian pair at
    ! components 2b-1 (x) and 2b (y), held as envelopes about the carrier
    ! exp(-i f z2/2rho), f = band(b)%freq. Band 1 is the fundamental; the rest
    ! are the odd harmonics asked for with avgHarmonics, in ascending order, so
    ! nComp = 2*size(band). Unallocated unaveraged, where the one resolved
    ! component holds every frequency the mesh can.
    type(tAvgBand), allocatable :: band(:)

    ! --- Active slab: the region this rank integrates ---------------------
    ! Indexed (node, component). Node extent tllen*ntrnds_G, where
    ! tllen = bz2 - fz2 + 1 includes a slippage buffer past ez2. mainlen is the
    ! buffer-free part the rank owns for output.
    real(kind=wp), allocatable :: ac_r(:,:), ac_i(:,:)      ! ac_rfield, ac_ifield

    ! --- Carried regions: field ahead of / behind the bunch ----------------
    ! Not integrated, only transported. Node extents tlflen, tlelen; often zero.
    real(kind=wp), allocatable :: fr_r(:,:), fr_i(:,:)      ! fr_rfield, fr_ifield
    real(kind=wp), allocatable :: bk_r(:,:), bk_i(:,:)      ! bk_rfield, bk_ifield

    ! --- Transposition buffers in FFTW slab layout -------------------------
    ! Hold all three regions. Filled by redist2FFTWlt, scattered back by
    ! redistbackFFT, consumed by diffraction.f90. Each component diffracts
    ! independently under the same operator.
    real(kind=wp), allocatable :: tre_fft(:,:), tim_fft(:,:)

    ! --- Decomposition: inseparable from the arrays above ------------------
    ! Active slab bounds and lengths
    integer(kind=ip) :: fz2, ez2, bz2, lTr, bz2PB
    integer(kind=ip) :: mainlen, tllen, fbuffLen, fbuffLenM

    ! Front region bounds and lengths
    integer(kind=ip) :: ffs, ffe, tlflen, tlflen_glob, tlflen4arr

    ! Back region bounds and lengths
    integer(kind=ip) :: ees, eee, tlelen, tlelen_glob, tlelen4arr

    ! Global (rank-0 gathered) counterparts of the bounds above, used when the
    ! whole field is collected onto one rank
    integer(kind=ip) :: fz2_GGG, ez2_GGG, ffs_GGG, ffe_GGG, ees_GGG, eee_GGG

    ! Per-rank layout tables: (region start, end) for every rank
    integer(kind=ip), allocatable :: ac_ar(:,:), ff_ar(:,:), ee_ar(:,:), ft_ar(:,:)

    ! --- Decomposition state ----------------------------------------------
    integer(kind=ip) :: iParaBas    ! basis for parallelism: electron/field/FFTW
    logical :: qUnique              ! .false. when every rank holds all nodes
    logical :: qStart_new

    ! Set, and then left set, once redistributing has failed to stop an
    ! electron overrunning the z2 buffer: calcBuff then sizes the buffer by
    ! its exact bound - see there.
    logical :: qExactBuff = .false.
end type tFieldValues

! ============================================================================
! 1c. RK4 WORKSPACE - scratch for one integration step, plus the inner-mesh
!     field carried between steps.
!
!     Deliberately NOT part of tSimulationContext. Two reasons:
!
!     - Lifetime. It is allocated and freed with the field layout (see
!       allocRK4/freeRK4, called from UndSection), not with the simulation.
!     - Aliasing. Routines such as upd8a take a field array and the field
!       object in the same call. If this lived at ctx%rk4, those calls would
!       pass a subobject of ctx alongside another part of ctx, which is the
!       pattern a compiler may assume cannot happen. As a sibling of ctx the
!       two are unrelated objects.
!
!     The inner-mesh field (in_r/in_i) lives here rather than in tFieldValues
!     because the outer mesh is authoritative: inner2Outer writes back before
!     every dump and every diffraction step, outer2Inner re-seeds afterwards.
!     It is a working copy whose lifetime is exactly this workspace's.
! ============================================================================
type :: tRK4Workspace
    ! Field scratch, indexed (node, envelope, stage). One envelope today; an
    ! elliptical undulator or a harmonic band adds another.
    !
    ! The envelope index sits in the middle so that a whole stage across every
    ! envelope, A_r(:,:,istage), is one contiguous rank-2 slice: that is what
    ! derivs and getrhs receive, and it is what lets the envelope loop live
    ! inside getrhs where the interpolation weights are shared. A single
    ! envelope's mesh array, A_r(:,ie,istage), is contiguous too, so it still
    ! passes to upd8a unchanged.
    real(kind=wp), allocatable :: A_r(:,:,:), A_i(:,:,:)        ! stage 0:3
    real(kind=wp), allocatable :: dadz_r(:,:,:), dadz_i(:,:,:)  ! stage 0:2
    real(kind=wp), allocatable :: in_r(:,:), in_i(:,:)          ! inner-mesh field, carried

    ! Beam scratch. One bunch however many envelopes there are, so unlike the
    ! field arrays these do not multiply - and their roles are irregular
    ! (d*t holds k2 then k4, d*m accumulates k2+k3), so they stay named rather
    ! than indexed by stage.
    real(kind=wp), allocatable :: xt(:), yt(:), z2t(:), pxt(:), pyt(:), pz2t(:)
    real(kind=wp), allocatable :: dxdx(:), dydx(:), dz2dx(:), dpxdx(:), dpydx(:), dpz2dx(:)
    real(kind=wp), allocatable :: dxt(:), dyt(:), dz2t(:), dpxt(:), dpyt(:), dpz2t(:)
    real(kind=wp), allocatable :: dxm(:), dym(:), dz2m(:), dpxm(:), dpym(:), dpz2m(:)
end type tRK4Workspace

! ============================================================================
! 2. ELECTRON PHASE SPACE TYPE - 6D particle data and metadata
! ============================================================================
type :: tElectronCloud
    ! Phase space coordinates (allocatable for each electron)
    real(kind=wp), allocatable :: x(:), y(:), z2(:)      ! Positions
    real(kind=wp), allocatable :: px(:), py(:)           ! Transverse momenta
    real(kind=wp), allocatable :: gamma(:)               ! Lorentz factor

    ! Electron metadata
    integer(kind=ipl) :: num_electrons                   ! iNumberElectrons_G
    integer(kind=ipl) :: num_electrons_global            ! iGloNumElectrons_G
    integer(kind=ipl), allocatable :: electrons_per_proc(:)  ! procelectrons_G

    ! Derived quantities
    real(kind=wp) :: peak_density                        ! npk_bar_G
    real(kind=wp) :: fill_factor, ata                    ! fillFact_G, ata_G

    ! Tracking
    real(kind=wp) :: z_interaction, z_last_step         ! sZi_G, sZlSt_G
end type tElectronCloud

! ============================================================================
! 3a. FEL FRAME TYPE - Immutable simulation-lifetime scaling frame
!     Set once at initialization; read by all elements and callees.
!     Will be owned by puffin_main (Phase 8) and passed as argument.
! ============================================================================
type :: tFELFrame
    ! Core parameters (set from input, never modified during integration)
    real(kind=wp) :: rho                    ! sRho_G - Pierce parameter
    real(kind=wp) :: aw                     ! sAw_G - undulator strength (reference)
    real(kind=wp) :: gamma_ref              ! sGammaR_G - reference Lorentz factor

    ! Derived scaling parameters (computed once in Jsetupcalcs)
    real(kind=wp) :: eta                    ! sEta_G - detuning parameter
    real(kind=wp) :: kappa                  ! sKappa_G - coupling strength

    ! Characteristic lengths
    real(kind=wp) :: lambda_w               ! lam_w_G - wiggler period
    real(kind=wp) :: lambda_r               ! lam_r_G - resonant radiation wavelength
    real(kind=wp) :: gain_length            ! lg_G - e-folding gain length
    real(kind=wp) :: cooperation_length     ! lc_G - cooperation/slippage length

    ! Scaling coefficient
    real(kind=wp) :: coefficient_1          ! cf1_G - setup scaling coefficient
end type tFELFrame

! ============================================================================
! 3b. UNDULATOR TYPE - Properties of the current undulator lattice element
!     Re-populated by initUndulator() on each UndSection call.
!     Stays local to UndSection throughout the migration.
! ============================================================================
type :: tUndulator
    ! Undulator field shape (per element from lattice arrays)
    character(32_IP) :: undulator_type          ! zUndType_G
    real(kind=wp) :: kx_undulator, ky_undulator ! kx_und_G, ky_und_G - off-axis wavenumbers

    ! Beta-function wavenumbers (per element)
    real(kind=wp) :: k_beta_x_sf, k_beta_y_sf  ! sKBetaXSF_G, sKBetaYSF_G - scaled beta
    real(kind=wp) :: k_beta                     ! sKBeta_G
    real(kind=wp) :: k_beta_x, k_beta_y         ! sKBetaX_G, sKBetaY_G

    ! Focusing
    real(kind=wp) :: focus_factor               ! sFocusfactor_G - natural focusing
    real(kind=wp) :: focus_factor_saved         ! sFocusfactor_save_G - backup
    real(kind=wp) :: fx, fy                     ! fx_G, fy_G - polarisation focusing

    ! Absorption
    real(kind=wp) :: beta_absorption            ! sBeta_G - per-element absorption

    ! Undulator ends modeling
    logical :: model_undulator_ends             ! qUndEnds_G
    real(kind=wp) :: z_start_undulator, z_end_undulator  ! sZFS, sZFE - ends geometry
    integer(kind=ip) :: undulator_position      ! iUndPlace_G

    ! Field-dependent parameters (updated during tapering mid-loop)
    real(kind=wp) :: n2col                      ! Fractional change in aw (evolves)
    real(kind=wp) :: n2col_initial              ! n2col0 - field strength at entry
    real(kind=wp) :: undulator_gradient         ! undgrad - d/dz of n2col
    real(kind=wp) :: z_taper_start              ! sz0 - z reference for taper
end type tUndulator

! ============================================================================
! 4. LATTICE ELEMENTS TYPE - All element types in one unified structure
! ============================================================================
type :: tLatticeElements
    ! Counters for each element type
    integer(kind=ip) :: num_undulators, num_chicanes, num_drifts
    integer(kind=ip) :: num_modulations, num_quadrupoles

    ! Overall tracking
    integer(kind=ip) :: cumulative_steps    ! iCsteps - sum across all modules
    integer(kind=ip) :: num_modules
    integer(kind=ip) :: module_count
    integer(kind=ip) :: current_module

    ! Per-element-type index counters (replacing module-level vars in acc_lattice.f90)
    integer(kind=ip) :: current_und_index
    integer(kind=ip) :: current_chic_index
    integer(kind=ip) :: current_drift_index
    integer(kind=ip) :: current_quad_index
    integer(kind=ip) :: current_modulation_index

    ! -------- UNDULATOR ELEMENTS --------
    real(kind=wp), allocatable :: und_z_mod(:)        ! zMod - position modulators
    real(kind=wp), allocatable :: und_field(:)        ! mf - field strength
    real(kind=wp), allocatable :: und_delta_z(:)      ! delmz - step size per module
    real(kind=wp), allocatable :: und_taper(:)        ! tapers - field taper
    real(kind=wp), allocatable :: und_ux(:), und_uy(:)  ! ux_arr, uy_arr - orientation
    real(kind=wp), allocatable :: und_kbx(:), und_kby(:)  ! kbnx_arr, kbny_arr
    character(32_ip), allocatable :: und_type(:)      ! zundtype_arr
    integer(kind=ip), allocatable :: und_nsteps(:)    ! nSteps_arr - steps per module

    ! -------- CHICANE ELEMENTS --------
    real(kind=wp), allocatable :: chic_zbar(:)        ! zbar position
    real(kind=wp), allocatable :: chic_slip(:)        ! Slip
    real(kind=wp), allocatable :: chic_disp(:)        ! Dispersion

    ! -------- DRIFT ELEMENTS --------
    real(kind=wp), allocatable :: drift_zbar(:)       ! zbar position

    ! -------- MODULATION ELEMENTS --------
    real(kind=wp), allocatable :: enmod_wavenum(:)    ! enmod_wavenum
    real(kind=wp), allocatable :: enmod_mag(:)        ! enmod_mag

    ! -------- QUADRUPOLE ELEMENTS --------
    real(kind=wp), allocatable :: quad_fx(:)
    real(kind=wp), allocatable :: quad_fy(:)

    ! Total undulator line length
    real(kind=wp) :: total_line_length
end type tLatticeElements

! ============================================================================
! 5. INTEGRATION STATE TYPE - Loop control and convergence tracking
! ============================================================================
type :: tIntegrationState
    ! Step counters
    integer(kind=ip) :: current_step        ! iStep
    integer(kind=ip) :: total_steps         ! nSteps
    integer(kind=ip) :: start_step          ! start_step (for resuming)
    integer(kind=ip) :: count               ! iCount (for output cycling)

    ! Step sizes and resolution
    real(kind=wp) :: step_parameter         ! sStep (may be normalized parameter)
    real(kind=wp) :: step_size              ! sStepSize (physical step size)

    ! Diffraction support
    real(kind=wp) :: diffraction_step_size  ! diffStep
    integer(kind=ip) :: steps_per_diffraction  ! iSteps4Diff

    ! Redistribution
    real(kind=wp) :: redistribution_length  ! sRedistLen_G
    integer(kind=ip) :: redistribution_step ! iRedistStp_G

    ! Current z position
    real(kind=wp) :: z_current              ! sZl (if tracked separately)

    ! Intermediate-output z tracker (was sZi_G global)
    real(kind=wp) :: z_inter

    ! Timing
    real(kind=wp) :: time_start, time_end
    real(kind=wp) :: time_debug1, time_debug2
end type tIntegrationState

! ============================================================================
! 6. OUTPUT CONFIGURATION TYPE - IO and data writing
! ============================================================================
type :: tOutputConfig
    ! Output descriptors for different data types
    TYPE(cArraySegment), allocatable :: array_electron(:)  ! tArrayE
    TYPE(cArraySegment), allocatable :: array_field(:)     ! tArrayA
    TYPE(cArraySegment) :: array_z                         ! tArrayZ for z position

    ! Write frequency
    integer(kind=ip) :: write_nth_steps         ! iWriteNthSteps
    integer(kind=ip) :: write_nth_steps_intermediate  ! iIntWriteNthSteps

    ! File names and paths
    character(1024_ip) :: main_filename         ! zFileName_G
    character(1024_ip) :: beam_filename         ! zBFile_G
    character(1024_ip) :: seed_filename         ! zSFile_G

    ! Output control flags
    logical :: write_hdf5                       ! qhdf5_G
    logical :: write_sdds                       ! qsdds_G
    integer(kind=ip) :: output_info_level       ! ioutInfo_G

    ! MPI displacement info (for ALLGATHERV)
    integer(kind=ip), allocatable :: field_recv_counts(:)   ! frecvs
    integer(kind=ip), allocatable :: field_displacements(:) ! fdispls

    ! Command line call (for reproducibility)
    character(132_ip) :: command_call           ! cmd_call_G
end type tOutputConfig

! ============================================================================
! 7. SIMULATION FLAGS TYPE - Boolean control flags
! ============================================================================
type :: tSimulationFlags
    ! Physics switches
    logical :: electrons_evolve              ! qElectronsEvolve_G
    logical :: field_evolve                  ! qFieldEvolve_G
    logical :: electron_field_coupling       ! qElectronFieldCoupling_G
    logical :: diffraction                   ! qDiffraction_G
    logical :: focusing                      ! qFocussing_G
    logical :: highpass_filter               ! qFilter

    ! Data management
    logical :: dump_on_crash                 ! qDump_G
    logical :: resume_from_dump              ! qResume
    logical :: write_output                  ! qWrite

    ! Simulation type
    logical :: one_dimensional               ! qOneD_G
    logical :: using_modules                 ! qMod_G

    ! Solver mode
    logical :: period_averaged               ! qAveraged_G - field held as a
                                             ! slowly varying envelope, quiver
                                             ! averaged out (see averaging.f90)

    ! Mesh properties
    logical :: fixed_mesh                    ! qFMesh_G
    logical :: fixed_charge                  ! qFixCharge_G
    logical :: use_emittance                 ! qUseEmit_G
    logical :: scaled_coordinates            ! qscaled_G
    logical :: initial_write_lattice         ! qInitWrLat_G
    logical :: dump_at_end                   ! qDumpEnd_G

    ! Particle arrays status
    logical :: parallel_arrays_ok             ! qPArrOK_G
    logical :: inner_xy_ok                    ! qInnerXYOK_G

    ! Seed field properties
    logical, allocatable :: field_round_edges(:)       ! qRndFj_G
    real(kind=wp), allocatable :: field_edge_sigma(:)  ! sSigFj_G
    logical, allocatable :: match_seed(:)              ! qMatchS_G

    ! Sequencing
    integer(kind=ip) :: num_sequential_parts ! nseqparts_G

    ! Field seed type
    integer(kind=ip) :: field_seed_type

    ! Electron input type
    integer(kind=ip) :: electron_input_type

    ! Tracking load method
    integer(kind=ip) :: tracking_load_method ! TrLdMeth_G

    ! Current mesh calculation
    integer(kind=ip) :: current_mesh_pts     ! npts_I_G
    real(kind=wp) :: current_mesh_dz2        ! dz2_I_G

    ! Seed rounding
    real(kind=wp), allocatable :: seed_sigma(:)  ! sSigEj_G
    logical, allocatable :: seed_round_edges(:)  ! qRndEj_G
end type tSimulationFlags

! ============================================================================
! 8. GLOBAL CONTEXT TYPE - Bundles physics, mesh, and state (optional master type)
! ============================================================================
type :: tSimulationContext
    ! Major data objects
    type(tFieldMesh) :: mesh         ! Global static grid
    type(tFieldValues) :: field      ! Per-rank field data + its decomposition
    type(tElectronCloud) :: electrons
    type(tFELFrame) :: frame         ! Simulation-lifetime scaling frame
    type(tUndulator) :: und          ! Current undulator element state
    type(tLatticeElements) :: lattice
    type(tIntegrationState) :: integration
    type(tOutputConfig) :: output
    type(tSimulationFlags) :: flags

    ! Initialization data (for restarts)
    type(cInitData) :: init_data

    ! Temporary arrays for RK4 intermediates
    real(kind=wp), allocatable :: dadz_w(:)  ! Temporary for derivative calculations

    ! Fourier transform scaling
    real(kind=wp) :: fourier_scale_factor   ! ffact
end type tSimulationContext

end module GlobalTypes
