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
!> Module containing the routines which read in the input files in Puffin.


module Read_data

use ArrayFunctions, only: iRe_PPerp_CG, iIm_PPerp_CG, iRe_Gam_CG, iRe_z2_CG, iRe_X_CG, iRe_Y_CG, &
  iRe_A_CG, iIm_A_CG, cArraySegment, IP, tProcInfo_G, tErrorLog_G, log_error, &
  filenamenoextension, filenameextension, WP
use puffin_constants, only: iX_CG, iY_CG, iZ2_CG, iPX_CG, iPY_CG, iGam_CG, iFieldEvolve_CG, &
  iElectronsEvolve_CG, iElectronFieldCoupling_CG, iDiffraction_CG, iFocussing_CG, iOneD_CG, &
  iDump_CG, iResume_CG
use Globals, only: nspinDX, nspinDY, iRedNodesX_G, iRedNodesY_G, fieldMesh, sperwaves_G, &
  qRndFj_G, sSigFj_G, qMatchS_G, qFMesh_G, nseqparts_G, qEquiXY_G, qFixCharge_G, fillFact_G, &
  qRndEj_G, sSigEj_G, iInputType_G, iGenHom_G, iReadDist_G, iReadMASP_G, iReadH5_G, &
  iFieldSeedType_G, iSimpleSeed_G, iReadH5Field_G, TrLdMeth_G, sKBetaXSF_G, sKBetaYSF_G, &
  qUndEnds_G, qhdf5_G, sRedistLen_G, iRedistStp_G, tArrayA, tArrayZ, iWriteNthSteps, cmd_call_G, &
  zBFile_G, zSFile_G, ioutInfo_G, qDiffraction_G, qFilter, qResume, qWrite, qscaled_G, &
  qAbsorbRealSpace, qAbsorbFused, qAbsorbKz2, qSmoothFilter, qDiffLocal, qDiffBlend, &
  sFiltDamp, iDiffHalo, &
  qRadial_G, NR_G, iMaxAzimMode_G, nModes_G, nspinDR, iRadialCoreNodes_G, iRadialBoundNodes_G, &
  iRadialDiffMethod_G, iRadialCNSubsteps_G, sFModelLengthR_G, sRadialStretch_G, &
  qInitWrLat_G, qDumpEnd_G, qAveraged_G, sLambdarPerCell_G, iAvgHarmonics_G, nAvgHarmMax_CG
use MASPin, only: nMPs4MASP_G
use cwrites, only: qWrArray_G, getwrarray
use randomGauss, only: setRandomSeed

use ParallelSetUp, only: initializeprocessors
use H5in, only: readh5fieldfilesingledump
implicit none (type, external)
private

public :: filenamenoextension, initializeprocessors, read_in, readh5fieldfilesingledump, &
          resolveNodesPerLambdar, nodesPerLambdarUnset

!> What nodesPerLambdar holds before the namelist is read, so that a value set
!> in the input file can be told from the default. See resolveNodesPerLambdar.
integer(kind=ip), parameter :: nodesPerLambdarUnset = -huge(1_ip)


contains

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Read in the namelist data files for Puffin.
!> @param[in] zfilename Name of the main input file passed to Puffin
!> at runtime.
!> @param[out] zDataFileName Base name of the sdds output files.
!> @param[out] qFormattedFiles Turn on ascii format files (in SDDS only)
!> @param[out] qResume Whether reuming from a previous run
!> @param[out] sZ0 Initial zbar
!> @param[out] LattFile Name of Puffin lattice file
!> @param[out] iWriteNthSteps Steps to write full 'raw' data at
!> @param[out] iWriteIntNthSteps Steps to write integrated data at
!> @param[out] tArrayZ SDDS filetype for Z data
!> @param[out] tArrayA SDDS filetype for field data
!> @param[out] tArrayVariables SDDS filetype for electron macroparticle dump data
!> @param[out] sLenEPulse 6*nbeams element array - Length of electron pulse in x, y, z2, px,
!> py, and gamma, in the simple beam case
!> @param[out] iNumNodes 3 element array - Number of field nodes in x, y, and z2
!> @param[out] sWigglerLength 3 element array - Length of radiation field mesh in
!> x, y, and z2
!> @param[out] nodesperlambda Number of radiation nodes to be used in the mesh
!> per reference resonant wavelength in z2.
!> @param[out] stepsPerPeriod Number of integration steps per undulator period
!> (ignored if lattuce is specified).
!> @param[out] nPeriods Number of periods in undulator. Ignored if lattice is
!> specified
!> @param[out] sQe Charge in the electron beam if simple beam input is used.
!> @param[out] q_noise If adding shot-noise to the beam (can switch off to see
!> only Coherent Spontaneous Emission (CSE))
!> iNumElectrons[out] Number of electron macroparticles in each dimension,
!> for simple beam case.
!> @param[out] sSigmaGaussian Gaussian sigma of electron beam density profile
!> in each dimension (use 1E8 for flat top) for simple beam input
!> @param[out] sElectronThreshold Macroparticle charge weight limit, below which
!> the electron macroparticle will be thrown away, expressed as a % of the mean
!> charge weight.
!> @param[out] bcenter Center of beam in z2 / t.
!> @param[out] gamma_d Array of size nbeams. Energy of beam in the simple beam case,
!> scaled to the reference energy (gamma_r). So gamma_d = 1 for beam energy
!> gamma_r.
!> @param[out] chirp Array of size nbeams. Energy chirp of electron beam in simple
!> beam case. Expressed in units of \f$ \frac{d \gamma}{d \bar{z}_2} \f$ in the
!> scaled case, and \f$ \frac{d \gamma}{d t} \f$ in the unscaled (SI) case. Only
!> specified in simple beam case.
!> @param[out] mag Magnitude of beam energy oscillation. The oscillation is
!> sinusoidal. Set to zero to have no energy oscillation. Default = 0. In units
!> of \f$ \gamma \f$
!> @param[out] fr Wavenumber \f$ (\frac{2 \pi}{\lambda}) \f$ of beam modulation.
!> @param[out] nbeams Number of electron beams input into FEL
!> @param[out] dist_f Name of external files to read from in the dist and
!> particle cases.
!> @param[out] qSimple If simple beam input is beaing used.
!> @param[out] sA0_Re Magnitude of x-polarized injected seed field, if used.
!> @param[out] sA0_Im Magnitude of y-polarized injected seed field, if used.
!> @param[out] sFiltFrac Cutoff frequency for high-pass filter in diffraction
!> step. Expressed as a fraction of the resonant reference frequency.
!> @param[out] sDiffFrac Length of the difraction step, in units of the undulator
!> period. Usually= 1.
!> @param[out] sBeta Absorption coefficient for absorbing boundaries in the
!> field mesh in the transverse plane.
!> @param[out] sRho FEL, or pierce, parameter
!> @param[out] saw Undulator parameter (peak, not rms) for reference frame
!> @param[out] sgamma_r Reference beam energy
!> @param[out] lambda_w Undulator period
!> @param[out] sEmit_n Array of length nbeams. Scaled RMS Beam emittance in
!> simple beam case.
!> @param[out] sux Relative magnitude of undulator magnetic field in
!> x-direction. Either sux OR suy should = 1. For Puffin undulator type
!> only.
!> @param[out] suy Relative magnitude of undulator magnetic field in
!> y-direction.
!> @param[out] taper Taper of magnetic undulator field as function of z, only
!> used in simple wiggler case (no lattice). In units of
!> \f$ \frac{d \alpha}{d \bar{z}} \f$.
!> @param[out] zUndType Undulator type to be use in simple wiggler case.
!> @param[out] sSigmaF Standard deviation of radiation seed field magnitude in
!> each dimension.
!> @param[out] freqf Frequency of seed field, scaled to the reference resonant
!> frequency.
!> @param[out] SmeanZ2 Mean position of seed in z2.
!> @param[out] ph_sh Phase shift of seed
!> @param[out] qFlatTopS If using flat top seed profile
!> @param[out] nseeds Number of radiation seeds
!> @param[out] qSwitches Various simulation control flags
!> @param[out] qMatched_A If matching transverse area of beam to wiggler. Simple
!> beam case only.
!> @param[out] qOK Error flag

subroutine read_in(zfilename, &
       qFormattedFiles, &
       qResume, &
       sZ0, &
       LattFile,&
       iWriteNthSteps, &
       iWriteIntNthSteps, &
       tArrayZ, &
       tArrayA, &
       tArrayVariables, &
       sLenEPulse, &
       iNumNodes, &
       sWigglerLength, &
       nodesperlambda, &
       stepsPerPeriod, &
       nperiods, &
       sQe, &
       Ipk, &
       q_noise, &
       iNumElectrons, &
       sSigmaGaussian, &
       sElectronThreshold, &
       bcenter, &
       gamma_d, &
       chirp, &
       mag, fr, &
       nbeams, &
       dist_f, &
       field_file, &
       qSimple, &
       sA0_Re, &
       sA0_Im, &
       sFiltFrac, &
       sDiffFrac, &
       sBeta, &
       srho, &
       saw, &
       sgamma_r, &
       lambda_w, &
       sEmit_n, &
       alphax, alphay, emitx, emity, &
       sux, &
       suy, &
       taper,    &
       zUndType, &
       sSigmaF, &
       freqf, SmeanZ2, &
       ph_sh, &
       iMPsZ2PerWave, &
       qFlatTopS, nseeds, &
       qSwitches, &
       qMatched_A, &
       qMeasure, &
       qOK)

       IMPLICIT NONE (type, external)

  CHARACTER(*),INTENT(IN) :: zfilename

  LOGICAL,           INTENT(OUT)  :: qFormattedFiles
  LOGICAL,           INTENT(OUT)  :: qResume
  REAL(KIND=WP) ,    INTENT(OUT)  :: sZ0
  CHARACTER(1024_IP),  INTENT(INOUT):: LattFile
  INTEGER(KIND=IP),  INTENT(OUT)  :: iWriteNthSteps, iWriteIntNthSteps
  TYPE(cArraySegment), INTENT(OUT) :: tArrayZ
  TYPE(cArraySegment), INTENT(OUT) :: tArrayA(:)
  TYPE(cArraySegment), INTENT(OUT) :: tArrayVariables(:)

  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: sLenEPulse(:,:)
  INTEGER(KIND=IP),  INTENT(OUT)  :: iNumNodes(:)

  REAL(KIND=WP),     INTENT(OUT)  :: sWigglerLength(:)

  REAL(KIND=WP),  ALLOCATABLE, INTENT(OUT)  :: sQe(:)
  LOGICAL,           INTENT(OUT)  :: q_noise

  INTEGER(KIND=IP),  ALLOCATABLE, INTENT(OUT)  :: iNumElectrons(:,:)

  REAL(KIND=WP),  ALLOCATABLE, INTENT(OUT)  :: sSigmaGaussian(:,:)

  REAL(KIND=WP),     INTENT(OUT)  :: sElectronThreshold
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: bcenter(:), gamma_d(:), &
                                              chirp(:), sEmit_n(:), &
                                              mag(:), fr(:), &
                                              alphax(:), alphay(:), emitx(:), &
                                              emity(:)
  real(kind=wp), allocatable, intent(inout) :: Ipk(:)
  INTEGER(KIND=IP), INTENT(INOUT) :: nbeams, nseeds

  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: sA0_Re(:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: sA0_Im(:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: freqf(:), SmeanZ2(:), &
                                              ph_sh(:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT)  :: sSigmaF(:,:)
  LOGICAL, ALLOCATABLE, INTENT(OUT) :: qFlatTopS(:)
  LOGICAL, INTENT(out) :: qSimple

  CHARACTER(1024_ip), ALLOCATABLE, INTENT(INOUT) :: dist_f(:), & !< particle distribution file
                                                field_file(:)    !< field input file (if any)

  REAL(KIND=WP),     INTENT(OUT)  :: sFiltFrac,sDiffFrac,sBeta
  REAL(KIND=WP),     INTENT(OUT)  :: srho
  REAL(KIND=WP),     INTENT(OUT)  :: saw
  REAL(KIND=WP),     INTENT(OUT)  :: sgamma_r, lambda_w
  REAL(KIND=WP),     INTENT(OUT)  :: sux
  REAL(KIND=WP),     INTENT(OUT)  :: suy
  REAL(KIND=WP),     INTENT(OUT)  :: taper
  character(32_IP),  intent(out)  :: zUndType
  LOGICAL,           INTENT(OUT)  :: qSwitches(:)
  LOGICAL, ALLOCATABLE, INTENT(OUT)  :: qMatched_A(:)
  integer(kind=ip), intent(inout), allocatable :: iMPsZ2PerWave(:)
  logical, intent(out) :: qMeasure
  LOGICAL,           INTENT(OUT)  :: qOK

! Define local variables

  ! Steps per lambda_w, nodes per lambda_r
  integer(kind=ip), intent(out) :: stepsPerPeriod, nodesperlambda, nperiods
  real(kind=wp) :: sPerWaves
  integer(kind=ip) :: iRedNodesX, iRedNodesY

  CHARACTER(1024_IP) :: beam_file, seed_file, wr_file
  character(1024_IP) :: zDataFileName
  LOGICAL :: qOKL!   TEMP VAR FOR NOW, SHOULD MAKE FOR EACH BEAM

  logical :: qWriteZ, qWriteA, &
             qWritePperp, qWriteP2, qWriteZ2, &
             qWriteX, qWriteY

  logical :: qOneD, qFieldEvolve, qElectronsEvolve, &
             qElectronFieldCoupling, qFocussing, &
             qDiffraction, qDump, qUndEnds, qhdf5, qsdds, &
             qscaled, qInitWrLat, qDumpEnd, qAveraged, qRadial

  integer(kind=ip) :: iNumNodesX, iNumNodesY, nodesPerLambdar
  integer(kind=ip) :: iNumNodesR, iMaxAzimMode, iRadialCoreNodes, iRadialBoundNodes
  integer(kind=ip) :: iRadialDiffMethod, iRadialCNSubsteps
  real(kind=wp) :: sFModelLengthX, sFModelLengthY, sFModelLengthZ2
  real(kind=wp) :: sFModelLengthR, sRadialStretch
  real(kind=wp) :: lambdarPerCell
  integer(kind=ip) :: avgHarmonics(nAvgHarmMax_CG)

  real(kind=wp) :: sKBetaXSF, sKBetaYSF

  real(kind=wp) :: sRedistLen
  integer(kind=ip) :: iRedistStp
  integer(kind=ip) :: meshType
  integer(kind=ip) :: ioutInfo
  integer(kind=ip) :: iRandSeed



!   redundant data!!! For compatibility only....

  real(kind=wp) :: Dfact, speout
  integer(kind=ip) :: iDumpNthSteps
  logical :: qSeparateFiles  !< Deprecated: accepted from old input files, does nothing




namelist /mdata/ qOneD, qFieldEvolve, qElectronsEvolve, &
                 qElectronFieldCoupling, qFocussing, &
                 qDiffraction, qFilter, qAbsorbRealSpace, qAbsorbFused, qUndEnds, &
                 qSmoothFilter, qDiffLocal, qDiffBlend, sFiltDamp, iDiffHalo, qAbsorbKz2, &
                 q_noise, qDump, qResume, qSeparateFiles, &
                 qFormattedFiles, qWriteZ, qWriteA, &
                 qWritePperp, qWriteP2, qWriteZ2, &
                 qWriteX, qWriteY, qsdds, qhdf5, &
                 beam_file, sElectronThreshold, &
                 iNumNodesY, iNumNodesX, &
                 nodesPerLambdar, sFModelLengthX, &
                 sFModelLengthY, sFModelLengthZ2, &
                 iRedNodesX, iRedNodesY, sFiltFrac, &
                 sDiffFrac, sBeta, seed_file, srho, &
                 sux, suy, saw, sgamma_r, &
                 lambda_w, zundType, taper, &
                 LattFile, stepsPerPeriod, nPeriods, &
                 sZ0, zDataFileName, iWriteNthSteps, &
                 iWriteIntNthSteps, &
                 qFMesh_G, sKBetaXSF, sKBetaYSF, sRedistLen, &
                 iRedistStp, qscaled, nspinDX, nspinDY, qInitWrLat, qDumpEnd, &
                 wr_file, qMeasure, DFact, iDumpNthSteps, speout, meshType, &
                 sPerWaves, ioutInfo, iRandSeed, qAveraged, lambdarPerCell, &
                 avgHarmonics, qRadial, iNumNodesR, iMaxAzimMode, sFModelLengthR, &
                 sRadialStretch, iRadialCoreNodes, iRadialBoundNodes, &
                 iRadialDiffMethod, iRadialCNSubsteps, nspinDR


! Begin subroutine:
! Set error flag to false

  qOK = .FALSE.

! Initialise array!
  qSwitches = .FALSE.

! Default vals...

  qOneD = .true.
  qFieldEvolve = .true.
  qElectronsEvolve = .true.
  qElectronFieldCoupling = .true.
  qFocussing = .false.
  qDiffraction = .true.
  qFilter = .true.
  qAbsorbRealSpace = .false.
  qAbsorbFused = .false.
  qAbsorbKz2 = .false.
  qSmoothFilter = .false.
  qDiffLocal = .false.
  qDiffBlend = .false.
  sFiltDamp = 5.0_wp
  iDiffHalo = 0_ip   ! automatic
  qAveraged = .false.
  qRadial = .false.
  iNumNodesR = 64_ip
  iMaxAzimMode = 0_ip
  sFModelLengthR = -1.0_wp
  sRadialStretch = 1.0_wp
  iRadialCoreNodes = -1_ip
  iRadialBoundNodes = 16_ip
  iRadialDiffMethod = 1_ip
  iRadialCNSubsteps = 0_ip
  nspinDR = -1_ip
  lambdarPerCell = 1.0_wp
  avgHarmonics = 0_ip
  q_noise = .true.
  qUndEnds = .false.
  qDump = .false.
  qResume = .false.
  qSeparateFiles = .false.
  qFormattedFiles = .false.
  qWriteZ = .true.
  qWriteA = .true.
  qWritePperp = .true.
  qWriteP2 = .true.
  qWriteZ2 = .true.
  qWriteX = .true.
  qWriteY = .true.
  qsdds = .false.
  qhdf5 = .true.
  qFMesh_G = .true.
  qscaled = .true.
  qInitWrLat = .false.
  qDumpEnd = .true.
  qMeasure = .true.
  Dfact = -1000.0_wp
  iDumpNthSteps = -1000_ip
  speout = -1000.0_wp
  ioutInfo = 1_ip

! Negative keeps the historical behaviour: seed the shot-noise RNG from the
! system clock, so each run is a fresh realisation. Set iRandSeed >= 0 in the
! input file to fix the realisation and make the run repeatable.

  iRandSeed = -1_ip
!  qplain = .false.

  beam_file = "beam_file.in"
  sElectronThreshold     = 0.05
  iNumNodesX             = 129
  iNumNodesY             = 129
  nodesPerLambdar        = nodesPerLambdarUnset   ! default: resolveNodesPerLambdar
  sFModelLengthX         = 1.0
  sFModelLengthY         = 1.0
  sFModelLengthZ2        = 4.0
  sPerWaves              = -1.0_wp
  iRedNodesX             = -1
  iRedNodesY             = -1
  nspinDX                = -1
  nspinDY                = -1
  sFiltFrac              = 0.3
  sDiffFrac              = 1.0
  sBeta                  = 1.0
  seed_file              = ""
  wr_file = ""
  srho                   = 0.01
  sux                    = 1.0
  suy                    = 1.0
  saw                    = 1.0
  sgamma_r               = 100.0
  lambda_w               = 0.04
  zundType               = ""
  taper                  = 0.0
  lattFile               = ""
  stepsPerPeriod         = 30
  nPeriods               = 8
  sZ0                    = 0.0
  zDataFileName          = ""
  iWriteNthSteps         = 30
  iWriteIntNthSteps      = 30
  meshType = 0_ip
  sKBetaXSF = -0.1_wp
  sKBetaYSF = -0.1_wp

  sRedistLen = -0.1_wp
  iRedistStp = -2_ip

! Open and read namelist

  open(168,file=zfilename, status="OLD", recl=80, delim="APOSTROPHE")
  read(168,nml=mdata)
  close(UNIT=168,STATUS="KEEP")

  if (qOneD) qDiffraction = .false.

  qSwitches(iOneD_CG) = qOneD
  qSwitches(iFieldEvolve_CG) = qFieldEvolve
  qSwitches(iElectronsEvolve_CG) = qElectronsEvolve
  qSwitches(iElectronFieldCoupling_CG) = qElectronFieldCoupling
  qSwitches(iFocussing_CG) = qFocussing
  qSwitches(iDiffraction_CG) = qDiffraction
  qSwitches(iResume_CG) = qResume
  qDiffraction_G = qDiffraction
  qSwitches(iDump_CG) = qDump

  qUndEnds_G = qUndEnds
  qAveraged_G = qAveraged
  qRadial_G = qRadial
  NR_G = iNumNodesR
  iMaxAzimMode_G = iMaxAzimMode
  nModes_G = 2_ip * max(0_ip, iMaxAzimMode) + 1_ip
  sFModelLengthR_G = sFModelLengthR
  sRadialStretch_G = sRadialStretch
  iRadialCoreNodes_G = iRadialCoreNodes
  iRadialBoundNodes_G = iRadialBoundNodes
  iRadialDiffMethod_G = iRadialDiffMethod
  iRadialCNSubsteps_G = iRadialCNSubsteps
  sLambdarPerCell_G = lambdarPerCell
  iAvgHarmonics_G = avgHarmonics
  qhdf5_G = qhdf5
  qscaled_G = qscaled
  qInitWrLat_G = qInitWrLat

  qDumpEnd_G = qDumpEnd


  tArrayZ%qWrite = qWriteZ
  tArrayZ%zVariable = "Z" ! Assign SDDS column names

  tArrayA(iRe_A_CG)%qWrite = qWriteA
  tArrayA(iRe_A_CG)%zVariable = "RE_A"

  tArrayA(iIm_A_CG)%qWrite = qWriteA
  tArrayA(iIm_A_CG)%zVariable = "IM_A"

  tArrayVariables(iRe_PPerp_CG)%qWrite = qWritePperp
  tArrayVariables(iRe_PPerp_CG)%zVariable = "RE_PPerp"
  tArrayVariables(iIm_PPerp_CG)%qWrite = qWritePperp
  tArrayVariables(iIm_PPerp_CG)%zVariable = "IM_PPerp"

  tArrayVariables(iRe_Gam_CG)%qWrite = qWriteP2
  tArrayVariables(iRe_Gam_CG)%zVariable = "Gamma"

  tArrayVariables(iRe_Z2_CG)%qWrite = qWriteZ2
  tArrayVariables(iRe_Z2_CG)%zVariable = "Z2"

  tArrayVariables(iRe_X_CG)%qWrite = qWriteX
  tArrayVariables(iRe_X_CG)%zVariable = "X"

  tArrayVariables(iRe_Y_CG)%qWrite = qWriteY
  tArrayVariables(iRe_Y_CG)%zVariable = "Y"


  iNumNodes(iX_CG) = iNumNodesX
  iNumNodes(iY_CG) = iNumNodesY
  call resolveNodesPerLambdar(nodesPerLambdar, qAveraged)
  nodesperlambda   = nodesPerLambdar
  sWigglerLength(iX_CG) = sFModelLengthX
  sWigglerLength(iY_CG) = sFModelLengthY
  sWigglerLength(iZ2_CG) = sFModelLengthZ2



  if (wr_file /= "") then
    qWrArray_G = .true.
    call getWrArray(wr_file)
  else
    qWrArray_G = .false.
  end if





!!!!!!!!!!!!
!!!! NEW SPACE
!!!!!!!!!!!!

  iRedNodesX_G = iRedNodesX
  iRedNodesY_G = iRedNodesY


  sKBetaXSF_G = sKBetaXSF
  sKBetaYSF_G = sKBetaYSF


  sRedistLen_G = sRedistLen
  iRedistStp_G = iRedistStp

  zBFile_G = beam_file
  zSFile_G = seed_file

  sPerWaves_G = sPerWaves

  fieldMesh = meshType

  ioutInfo_G = ioutInfo

! Hand the base RNG seed straight to the module that owns it, rather than out
! through this routine's argument list and back down through setup. Nothing
! between here and the macroparticle generation has any use for it.

  call setRandomSeed(iRandSeed)


  if (DFact /= -1000.0_wp) then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then

      print*, ""
      print*, "WARNING: Use of Dfact deprecated. It is kept only so your"
      print*, "old input files will not break!! It will do nothing. To specify"
      print*, "chicane strengths, please use the lattice file."
      print*, ""

    end if
  end if


  if (iDumpNthSteps /= -1000_ip) then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then

      print*, ""
      print*, "WARNING: Use of iDumpNthSteps deprecated. It is kept only so your"
      print*, "old input files will not break!! It will do nothing."
      print*, ""

    end if
  end if

  if (speout /= -1000.0_wp) then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then

      print*, ""
      print*, "WARNING: Use of speout deprecated. It is kept only so your"
      print*, "old input files will not break!! It will do nothing."
      print*, ""

    end if
  end if

  if (qSeparateFiles) then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then

      print*, ""
      print*, "WARNING: Use of qSeparateFiles deprecated. It is kept only so your"
      print*, "old input files will not break!! It will do nothing."
      print*, ""

    end if
  end if

  if (zDataFileName /= "") then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then

      print*, ""
      print*, "WARNING: Use of zDataFileName deprecated. It is kept only so your"
      print*, "old input files will not break!! It will do nothing."
      print*, ""

    end if
  end if


  CALL read_beamfile(qSimple, dist_f, beam_file,sEmit_n,sSigmaGaussian,sLenEPulse, &
                     alphax, alphay, emitx, emity, &
                     iNumElectrons,sQe, Ipk, chirp,bcenter, mag, fr, gamma_d,nbeams, &
                     qMatched_A, iMPsZ2PerWave, qOneD, qOKL)

  CALL read_seedfile(seed_file,nseeds,sSigmaF,sA0_Re,sA0_Im,freqf,&
                     ph_sh, qFlatTopS,SmeanZ2,field_file,qscaled,qOKL)

  call FileNameNoExtension(beam_file, zBFile_G, qOKL)

  if (seed_file == "") then
    zSFile_G = "unused"
  else
    call FileNameNoExtension(seed_file, zSFile_G, qOKL)
  end if

! For 'proper' 1D beam i.e. no energy spread

  if ((qOneD) .and. (iNumElectrons(1,6) == 1)) then
    qEquiXY_G = .true.
  end if

! ---- Fixing hdf5 always on - sdds removed!

  qhdf5_G = .true.


  IF  (.NOT. qOKL) GOTO 1000

  call get_exec()

!  CALL read_seedfile(32_IP)  ! SOON !


! Set the error flag and exit
  qOK = .TRUE.
  GOTO 2000

1000 CALL log_error("Error in read_data:read_in",tErrorLog_G)
  PRINT*,"Error in readData"
2000 CONTINUE

END SUBROUTINE read_in


!> Give nodesPerLambdar its default, 17, if the input file did not set it, and
!> warn if it did in averaged mode. There the z2 mesh is set by lambdarPerCell
!> alone, so whatever nodesPerLambdar says has no effect on the run. Any value
!> set is warned about, 17 included: it is no less ignored for being the
!> default.
!> @param[inout] nNodes nodesPerLambdar as read; nodesPerLambdarUnset if not set
!> @param[in] qAvg Period-averaged mode (qAveraged)
!> @param[out] qIgnored True if a value was set and averaged mode ignores it

subroutine resolveNodesPerLambdar(nNodes, qAvg, qIgnored)

  integer(kind=ip), intent(inout) :: nNodes
  logical, intent(in) :: qAvg
  logical, intent(out), optional :: qIgnored

  logical :: qIgnoredL

  qIgnoredL = qAvg .and. (nNodes /= nodesPerLambdarUnset)
  if (present(qIgnored)) qIgnored = qIgnoredL

  if (nNodes == nodesPerLambdarUnset) nNodes = 17_ip

  if (qIgnoredL .and. tProcInfo_G%qRoot) then
    print "(a,i0,a)", " WARNING: nodesPerLambdar = ", nNodes, &
          " is ignored in averaged mode (qAveraged)."
    print "(a)", "   The z2 field mesh is set by lambdarPerCell, the cell size in resonant"
    print "(a)", "   wavelengths (default 1.0, one node per wavelength). Remove"
    print "(a)", "   nodesPerLambdar, and set lambdarPerCell to change the mesh."
  end if

end subroutine resolveNodesPerLambdar

!********************************************************


SUBROUTINE read_beamfile(qSimple, dist_f, be_f, sEmit_n,sSigmaE,sLenE, &
                         alphax, alphay, emitx, emity, &
                         iNumElectrons,sQe, Ipk, chirp, bcenter, mag, fr,gammaf,nbeams,&
                         qMatched_A, iMPsZ2PerWave, qOneD, qOK)

  IMPLICIT NONE (type, external)


! Read the beamfile into Puffin


!                     ARGUMENTS

  LOGICAL, INTENT(OUT) :: qSimple
  CHARACTER(*), INTENT(IN) :: be_f     ! beam file name
  CHARACTER(1024_ip), INTENT(INOUT), ALLOCATABLE :: dist_f(:)     ! dist file names
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: sEmit_n(:),chirp(:), mag(:), fr(:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: sSigmaE(:,:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: sLenE(:,:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: alphax(:), alphay(:), emitx(:), &
                                             emity(:)
  real(kind=wp), allocatable, intent(inout) :: Ipk(:)
  INTEGER(KIND=IP), ALLOCATABLE, INTENT(OUT) :: iNumElectrons(:,:)
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: sQe(:),bcenter(:),gammaf(:)
  INTEGER(KIND=IP), INTENT(INOUT) :: nbeams
  LOGICAL, INTENT(OUT) :: qOK
  logical, intent(inout), allocatable :: qMatched_A(:)
  integer(kind=ip), intent(inout), allocatable :: iMPsZ2PerWave(:)
  logical, intent(in) :: qOneD
  logical :: qEquiXY
  logical, allocatable :: qOneDCold(:)
  integer(kind=ip) :: nseqparts
  real(kind=wp) :: fillFact

!                     LOCAL ARGS

  INTEGER(KIND=IP) :: b_ind, TrLdMeth
  integer(kind=ip), allocatable :: iNumMPs(:,:)
  integer(kind=ip), allocatable :: inmps1DGam(:)
  logical :: qFixCharge, qAMatch
  integer(kind=ip), allocatable :: iNumMPsD(:,:)
  CHARACTER(96) :: dtype

  character(:), allocatable :: fext
  logical :: qdirect ! if filename is h5, directly read in


! Declare namelists

  namelist /nblist/ nbeams, dtype
  namelist /blist/ sSigmaE, sLenE, iNumElectrons, iNumMPs, &
                   sEmit_n, sQe, bcenter,  gammaf, &
                   chirp, mag, fr, qRndEj_G, sSigEj_G, &
                   qMatched_A, qEquiXY, nseqparts, qFixCharge, &
                   alphax, alphay, emitx, emity, TrLdMeth, fillFact, &
                   iMPsZ2PerWave, inmps1DGam, qOneDCold, Ipk


  namelist /bdlist/ dist_f, nMPs4MASP_G, nseqparts, inmps1DGam, qOneDCold, TrLdMeth
  namelist /bh5list/ dist_f

  qOK = .false.

  qAMatch = .false.

  call FileNameExtension(be_f, fext, qOK)

  qdirect = .false.
  if (fext == ".h5") qdirect = .true.

! Open the file
!  OPEN(UNIT=168,FILE=be_f,IOSTAT=ios,&
!    ACTION='READ',POSITION='REWIND')
!  IF  (ios/=0_IP) THEN
!    CALL Error_log('Error in read_in:OPEN(input file) not performed correctly, &
!      IOSTAT/=0',tErrorLog_G)
!    GOTO 1000
!  END IF

!     Read in file header to get number of beams

!  READ(UNIT=168,FMT=*) dum1, dum2, dtype
!  dtype = TRIM(ADJUSTL(dtype))


!!!!! Need to make qMatched an array
!!!!! Maybe make qMathcField or something to choose which beam is matched to transverse
!!!!! field area (numerically - sampling wise)..???


!  Default vals

  nbeams = 1
  dtype = "simple"



! Read first namelist - number of beams only

  if (.not. qdirect) then
    open(161,file=be_f, status="OLD", recl=80, delim="APOSTROPHE")
    read(161,nml=nblist)
  else
    dtype = "h5"
  end if


! Allocate arrays

  allocate(sSigmaE(nbeams,6))
  allocate(sLenE(nbeams,6))
  allocate(iNumElectrons(nbeams,6), iNumMPs(nbeams,6))
  allocate(sEmit_n(nbeams),sQe(nbeams),bcenter(nbeams),gammaf(nbeams))
  allocate(Ipk(nbeams))
  allocate(chirp(nbeams), qMatched_A(nbeams))
  allocate(mag(nbeams), fr(nbeams))
  allocate(qRndEj_G(nbeams), sSigEj_G(nbeams))
  allocate(alphax(nbeams), alphay(nbeams))
  allocate(emitx(nbeams), emity(nbeams))
  allocate(iMPsZ2PerWave(nbeams))
  allocate(qOneDCold(nbeams))
  allocate(inmps1DGam(nbeams))


! &&&&&&&&&& Default vals

  sSigmaE(1,1:2) = 1.0_wp
  sSigmaE(1,3) = 1E8
  sSigmaE(1,4:5) = 1.0_wp
  sSigmaE(1,6) = 0.001_wp

  sLenE(1,1:2) = 6.0_wp
  sLenE(1,3) = 1.0_wp
  sLenE(1,4:5) = 6.0_wp
  sLenE(1,6) = 0.006_wp

  iNumElectrons(1,1:2) = 1
  iNumElectrons(1,3) = -1
  iNumElectrons(1,4:5) = 1
  iNumElectrons(1,6) = 19

  iNumMPs(1,1:2) = 1
  iNumMPs(1,3) = -1
  iNumMPs(1,4:5) = 1
  iNumMPs(1,6) = 19

  iMPsZ2PerWave(:) = -1
  inmps1DGam = -1
  qOneDCold(:) = .false.

  if (qOneD) then

    nseqparts = 19_ip
    TrLdMeth = 0_ip

  else

    nseqparts = 1000_ip
    TrLdMeth = 2_ip

  end if

  sEmit_n = -1.0_wp
  sQe = 1E-9
  Ipk = -1.0_wp
  bcenter = 0.0_wp
  gammaf = 1.0_wp
  chirp = 0.0_wp
  qMatched_A = .false.
  mag = 0.0_wp
  fr = 1.0_wp
  qRndEj_G = .true.
  sSigEj_G = 0.02_wp
  qEquiXY = .false.
  qSimple = .false.
  qFixCharge = .false.
  alphax = 0.0_wp
  alphay = 0.0_wp
  emitx = -1.0_wp
  emity = -1.0_wp
  fillFact = 1_wp

! &&&&&&&&&&&&&&&&&&&&&

  if (dtype == "simple") then

! Read in arrays

    iInputType_G = iGenHom_G
    qSimple = .true.

    read(161,nml=blist)

    close(UNIT=161,STATUS="KEEP")

    if (iNumElectrons(1,3) /= -1) then

      if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
        print*,""
        print*, "Warning: use of iNumElectrons in beam file is deprecated."
        print*, "It will be removed in a future release."
        print*, "In the future, use iNumMPs instead."
        print*,""
      end if

      iNumMPs = iNumElectrons
    else
      iNumElectrons = iNumMPs
      if ((iNumMPs(1,3) == -1_ip) .and. (iMPsZ2PerWave(1) == -1_ip) ) then
        if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
          print*, ""
          print*, "Warning: Numbers of Macroparticles to use have not been specified."
          print*,""
        end if
      end if
    end if

    if (qOneD) then

      do b_ind = 1, nbeams

        if (qOneDCold(b_ind)) then

          iNumMPs(b_ind,6) = 1_ip
          iNumElectrons(b_ind,6) = 1_ip

        else

          if (inmps1DGam(b_ind) > 0_ip) then

            iNumMPs(b_ind,6) = inmps1DGam(b_ind)
            iNumElectrons(b_ind,6) = inmps1DGam(b_ind)

          end if

        end if

      end do

    end if

  else if (dtype == "dist") then


!    Need to change this to namelist - could have array of strings...??
!    And can the namelist define each element individually....????


    iInputType_G = iReadDist_G

!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*) nbeams
!
    allocate(dist_f(nbeams))
    allocate(iNumMPsD(nbeams,5_ip))

    iNumMPsD = -1_ip

    read(161,nml=bdlist)

    close(UNIT=161,STATUS="KEEP")

    iNumElectrons(:,iX_CG) = iNumMPsD(:,1)
    iNumElectrons(:,iY_CG) = iNumMPsD(:,2)
    iNumElectrons(:,iPX_CG) = iNumMPsD(:,3)
    iNumElectrons(:,iPY_CG) = iNumMPsD(:,4)
    iNumElectrons(:,iGam_CG) = iNumMPsD(:,5)

    if (TrLdMeth == 0_ip) then
      if (.not. qOneD) then
        if ( iNumMPsD(1,1) < 0_ip ) then
          if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
            print*, ""
            print*, "Warning: Numbers of Macroparticles (iNumMPsD) to use have not been specified."
            print*,""
          end if
        end if
      end if
    end if


    if (TrLdMeth == 0_ip) then
      if (qOneD) then
        do b_ind = 1, nbeams
          if (( iNumMPsD(b_ind, 5) < 0_ip ) .and. (inmps1DGam(b_ind) < 0_ip) .and. &
              (.not. qOneDCold(b_ind)) ) then
            if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
              print*, ""
              print*, "Warning: Numbers of Macroparticles (iNumMPsD or inmps1DGam) &
                       &to use have not been specified."
              print*, "...in beam ", b_ind
              print*,""
            end if
          end if
        end do
      end if
    end if



    if (qOneD) then

      do b_ind = 1, nbeams

        if (qOneDCold(b_ind)) then

          iNumElectrons(b_ind, iGam_CG) = 1_ip

        else

          if (inmps1DGam(b_ind) > 0_ip) then

            iNumElectrons(b_ind, iGam_CG) = inmps1DGam(b_ind)

          end if

        end if

      end do

      iNumElectrons(:, iX_CG) = 1
      iNumElectrons(:, iY_CG) = 1
      iNumElectrons(:, iPX_CG) = 1
      iNumElectrons(:, iPY_CG) = 1

    end if


    sLenE = 1
    sSigmaE = 1

!    !!!!!!!!!!!!!!!!
!    !!!!!!!!!!!!!!!!
!    ! READ IN FNAMES
!    !!!!!!!!!!!!!!!!
!    !!!!!!!!!!!!!!!!
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!    READ(UNIT=161,FMT=*)
!
!    DO b_ind = 1, nbeams
!      READ(UNIT=161,FMT=*) dist_f(b_ind)
!    END DO
!
!    CLOSE(UNIT=161,STATUS='KEEP')

  else if (dtype == "particle") then

    if (nbeams /= 1) then

      if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
         print*, "WARNING - currently only 1 file", &
                                      "is supported for the particle beam type"
         print*, "Only the 1st file will be read in...."
      end if

    end if

    allocate(dist_f(nbeams))

    iInputType_G = iReadMASP_G
    nMPs4MASP_G = 3455789_ip  ! default?

    read(161,nml=bdlist)

    close(UNIT=161,STATUS="KEEP")

  else if (dtype == "h5") then
    if (nbeams /= 1) then

      if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
        print*, "WARNING - currently only 1 file", &
                                      "is supported for the h5 beam type"
        print*, "Only the 1st file will be read in...."
      end if

    end if
    allocate(dist_f(nbeams))
    iInputType_G = iReadH5_G

    if (.not. qdirect) then
      read(161,nml=bh5list)
      close(UNIT=161,STATUS="KEEP")
    else
      dist_f = be_f
    end if

  end if

  if (qEquiXY) then
    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
      print*, ""
      print*, "************************************************"
      print*, "WARNING - use of qEquiXY deprecated - use TrLdMeth instead"
      print*, "To recover qEquiXY=.true. behaviour, use TrLdMeth = 0"
      print*, "For now, TrLdMeth will be set to = 0 for you"
    end if
    TrLdMeth = 0_ip
  end if

  if (TrLdMeth == 0_ip) then
    qEquiXY = .true.
  end if

  qEquiXY_G = qEquiXY
  nseqparts_G = nseqparts
  qFixCharge_G = qFixCharge
  TrLdMeth_G = TrLdMeth
  fillFact_G = fillFact



  do b_ind = 1, nbeams

    if (sEmit_n(b_ind) > 0.0_wp) then
      if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
        print*, ""
        print*, "************************************************"
        print*, "WARNING - use of sEmit_n deprecated - use emitx and emity instead"
        print*, "For now, emitx and emity will = sEmit_n where not specified"
      end if

      if (emitx(b_ind) <= 0.0_wp) emitx(b_ind) = sEmit_n(b_ind)
      if (emity(b_ind) <= 0.0_wp) emity(b_ind) = sEmit_n(b_ind)

    end if

  end do



  do b_ind = 1, nbeams

    if (emitx(b_ind) <= 0.0_wp) then
      alphax(b_ind) = 0.0_wp
    end if

    if (emity(b_ind) <= 0.0_wp) then
      alphay(b_ind) = 0.0_wp
    end if

    if (qMatched_A(b_ind)) then
      qAMatch = .true.
      alphax(b_ind) = 0.0_wp
      alphay(b_ind) = 0.0_wp
    end if

  end do


  if (qAMatch) then

    if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
      print*, ""
      print*, "************************************************"
      print*, "You have chosen to match at least one beam"
      print*, "Please recall that the matching is only done", &
                                  "for the in-undulator weak or strong focusing ", &
                                  "of the first module, and not for any FODO lattice!!! "
      print*, "alphax and alphay will then be ignored...."
      print*, "(if this is 1D then you wont care about this!)"
    end if

  end if

  deallocate(qOneDCold)
  deallocate(inmps1DGam)

!  if (emitx(1) <= 0.0_wp) emitx(1) = 1.0_wp
!  if (emity(1) <= 0.0_wp) emity(1) = 1.0_wp

!  if (alphax(1) <= 0.0_wp) alphax(1) = 1.0_wp
!  if (alphay(1) <= 0.0_wp) alphay(1) = 1.0_wp


! Set the error flag and exit
  qOK = .TRUE.
  GOTO 2000

     CALL log_error("Error in Read_Data:read_beamfile",tErrorLog_G)
    PRINT*,"Error in read_beamfile"
2000 CONTINUE

END SUBROUTINE read_beamfile

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

SUBROUTINE read_seedfile(se_f, nseeds,sSigmaF,sA0_X,sA0_Y,freqf,ph_sh,&
                         qFlatTop, meanZ2,field_file,qsc, qOK)

  IMPLICIT NONE (type, external)

!                     ARGUMENTS

  CHARACTER(*), INTENT(IN) :: se_f     ! seed file name
  REAL(KIND=WP), ALLOCATABLE, INTENT(OUT) :: sSigmaF(:,:), &
                                             sA0_X(:),sA0_Y(:), &
                                             freqf(:), meanZ2(:), &
                                             ph_sh(:)
  CHARACTER(len=1024), INTENT(INOUT), ALLOCATABLE :: field_file(:) ! field file names
  INTEGER(KIND=IP), INTENT(INOUT) :: nseeds

  LOGICAL, ALLOCATABLE, INTENT(OUT) :: qFlatTop(:)
  logical, intent(in) :: qsc
  LOGICAL, INTENT(OUT) :: qOK

!                     LOCAL ARGS

  CHARACTER(len=1024) :: dtype

  character(:), allocatable :: fext
  logical :: qdirect ! if filename is h5, directly read in

  namelist /nslist/ nseeds,dtype
  namelist /slist/ freqf, ph_sh, sA0_X, sA0_Y, sSigmaF, &
                   qFlatTop, meanZ2, qRndFj_G,  sSigFj_G, &
                   qMatchS_G
  namelist /sh5list/ field_file

  qOK = .FALSE.

  call FileNameExtension(se_f, fext, qOK)

  qdirect = .false.

  if (fext == ".h5") qdirect = .true.


! Default vals

  nseeds = 1
  dtype = "simple"
  allocate(field_file(1))
  field_file = ""

!   Open the file
  if (se_f /= "") then
    if (.not. qdirect) then
      open(161,file=se_f, status="OLD", recl=80, delim="APOSTROPHE")
      read(161,nml=nslist)
    else
      dtype = "h5"
    end if
  end if

  allocate(sSigmaF(nseeds,3))
  allocate(sA0_X(nseeds), sA0_Y(nseeds), ph_sh(nseeds))
  allocate(freqf(nseeds),qFlatTop(nseeds),meanZ2(nseeds))
  allocate(qRndFj_G(nseeds), sSigFj_G(nseeds))
  allocate(qMatchS_G(nseeds))

!  Default value

  if (qsc) then
    sSigmaF(:,1) = 0.1
    sSigmaF(:,2) = 0.1
    sSigmaF(:,3) = 1.0
  else
    sSigmaF(:,1) = 50.0e-6
    sSigmaF(:,1) = 50.0e-6
    sSigmaF(:,1) = 1.0e-12
  end if
  freqf = 1.0_wp
  ph_sh = 0.0_wp
  sA0_X = 0.0_wp
  sA0_Y = 0.0_wp
  qFlatTop = .false.
  meanZ2 = 0.0_wp
  qRndFj_G = .false.
  sSigFj_G = sSigmaF(:,3) / 100.0_wp
  qMatchS_G = .true.
  if (dtype == "simple") then
    if (se_f /= "") then
      read(161,nml=slist)
      close(UNIT=161,STATUS="KEEP")
    end if

    iFieldSeedType_G=iSimpleSeed_G

! Set the error flag and exit
    qOK = .TRUE.
    GOTO 2000
  end if



  if (dtype == "h5") then
    iFieldSeedType_G=iReadH5Field_G

    if (se_f /= "") then
      if (.not. qdirect) then
        read(161,nml=sh5list)
        close(UNIT=161,STATUS="KEEP")
      else
        field_file = se_f
      end if
    end if

    qOK = .TRUE.
    GOTO 2000

  end if

     CALL log_error("Error in Read_Data:read_seedfile",tErrorLog_G)
    PRINT*,"Error in read_seedfile"
2000 CONTINUE



END SUBROUTINE read_seedfile


subroutine get_exec()


! Retrieves command line used to initiate run

  call get_command(cmd_call_G)

end subroutine get_exec


END MODULE Read_data
