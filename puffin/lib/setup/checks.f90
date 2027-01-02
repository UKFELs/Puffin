! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Module to check various parameters specified in the input file
!> by the user

module checks

use puffin_kinds, only: long, WP, IP
use IO, only: tErrorLog_G, log_error
use puffin_constants, only: pi, iX_CG, iY_CG, iZ2_CG, iPX_CG, iPY_CG, iGam_CG, &
  iDiffraction_CG, iFocussing_CG, iOneD_CG, iResume_CG, nTransBoundNodes_CG
use Globals, only: qRndFj_G, sSigFj_G, qRndEj_G, sSigEj_G, gExtEj_G, sStepSize, nSteps, &
                   qAveraged_G, sLambdarPerCell_G, iInputType_G, iGenHom_G, iReadH5_G, &
                   iReadMASP_G, &
                   iFieldSeedType_G, iReadH5Field_G, fieldMesh, iPeriodic, iAvgHarmonics_G, &
                   qSmoothFilter, sperwaves_G, qOneD_G, qDiffLocal, iDiffHalo, &
                   qRadial_G, NR_G, iMaxAzimMode_G, iRadialBoundNodes_G, iRadialDiffMethod_G, &
                   iRadialCNSubsteps_G, sRadialStretch_G, iRadialCoreNodes_G, nspinDR, &
                   qAbsorbKz2
use RadialGrid, only: iRadialDiffCN_CG, iRadialDiffDHT_CG
use puffin_mpiInfo, only: tProcInfo_G
use particleFunctions, only: iTopHatDistribution_CG, gaussian
use grids, only: getinttypes
use ParallelSetUp, only: stopcode
use mpi, only: MPI_FINALIZE
use GlobalTypes, only: tLatticeElements, tFELFrame
use averaging, only: getAvgUndAmps, getAvgPolarisation, getAvgResonanceShift

implicit none (type, external)
private

public :: checkparameters, chkAveraged, chkAvgLattice, chkAvgMesh, getAvgBandGap, chkSmoothFilter, &
          noDiffFilterCutoff, chkDiffHalo, chkTransBoundary, minTransNodes, chkRadial, &
          chkAbsorbKz2


contains

subroutine CheckParameters(sLenEPulse,iNumElectrons,nbeams,&
       sLengthofElm,iNodes,sWigglerLength,sStepSize,&
       nSteps,srho,saw,sgammar,mag,sSigE,f_x, f_y, &
       qSwitches,qSimple,sSigF, &
       freqf, SmeanZ2, qFlatTopS, nseeds, qOK)

  implicit none (type, external)

! Subroutine to check that the electron and field
! parameters are sensible.
!
! Code for the checks originally written by Cynthia Nam
! and Dr Pamela Johnston. This subroutine was initially
! created by collecting the code from parts of an older
! code. It has been modified further to include other checks,
! and modified to be compatible with the fuller
! parallelization of this code.
!
!                ARGUMENTS

  REAL(KIND=WP),INTENT(INOUT) :: sLenEPulse(:,:)
  INTEGER(KIND=IP),INTENT(INOUT) :: iNumElectrons(:,:)
  INTEGER(KIND=IP), INTENT(IN) :: nbeams, nseeds
  REAL(KIND=WP),INTENT(INOUT) :: sLengthofElm(:)
  INTEGER(KIND=IP),INTENT(INOUT) :: iNodes(:)
  REAL(KIND=WP), INTENT(INOUT) :: sWigglerLength(:)
  REAL(KIND=WP), INTENT(INOUT) :: sStepSize
  INTEGER(KIND=IP), INTENT(INOUT) :: nSteps
  REAL(KIND=WP), INTENT(IN) :: srho,saw,sgammar
  real(kind=wp), intent(in) :: mag(:)
  REAL(KIND=WP), INTENT(INOUT) :: sSigE(:,:), sSigF(:,:), &
                                  freqf(:), SmeanZ2(:)
  REAL(KIND=WP), INTENT(INOUT) :: f_x, f_y
  LOGICAL, INTENT(INOUT) :: qSwitches(:)
  logical, intent(in) :: qSimple, qFlatTopS(:)
  LOGICAL, INTENT(OUT)  :: qOK

!           Local vars

  INTEGER(KIND=IP) :: i
  LOGICAL :: qOKL

  qOK = .FALSE.

  if (qSimple) call check1D(qSwitches(iOneD_CG), qSwitches(iDiffraction_CG), &
                             qSwitches(iFocussing_CG), iNodes)

  do i = 1,nbeams

    if (qSimple) then

      call chkESampleLens(sLenEPulse(i,:),iNumElectrons(i,:), srho,qSwitches(iOneD_CG),qOKL)
      if (.NOT. qOKL) goto 1000

    end if

  end do

  call stpFSampleLens(iNodes,sWigglerLength,sLengthOfElm,qSwitches(iOneD_CG),qOKL)

  if (qRadial_G) then
    call chkRadial(qSwitches(iOneD_CG), qSwitches(iDiffraction_CG), qSwitches(iResume_CG), qOKL)
    if (.NOT. qOKL) goto 1000
  else
    call chkTransBoundary(iNodes, qSwitches(iOneD_CG), qSwitches(iDiffraction_CG), qOKL)
    if (.NOT. qOKL) goto 1000
  end if

  call chkAveraged(qSwitches(iResume_CG), iNodes(iZ2_CG), freqf, sSigE, mag, qOKL, &
                   qOneD=qSwitches(iOneD_CG))
  if (.NOT. qOKL) goto 1000

  if (qSimple) then

    call chkFSampleLens(iNodes,sWigglerLength,sLengthOfElm,srho,qOKL)
    if (.NOT. qOKL) goto 1000

    call checkIntSampling(sStepSize,nSteps,sLengthOfElm,qSwitches,qOKL)
    if (.NOT. qOKL) goto 1000

    call checkFreeParams(srho,saw,sgammar,f_x,f_y,qOKL)
    if (.NOT. qOKL) goto 1000

    call checkOscMag(sgammar, mag, nbeams)

    call checkRndEjLens(iNumElectrons, sLenEPulse, sSigE, nbeams)

!   Work out charge for each beam...

!    call calcCharge()


    do i = 1, nSeeds

      call chkFldBnds(qFlatTopS(i), qRndFj_G(i), sSigF(i,iZ2_CG), sSigFj_G(i), &
                      SmeanZ2(i))

    end do


  end if






!  if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 1)) then
!      print '(I5,1X,A17,1X,F8.4)',nsteps,&
!      'Step(s) and z-bar=',nsteps*sStepSize
!  end if

!     Set error flag and exit

  qOK = .true.

  goto 2000

1000 call log_error("Error in setupcalcs:CheckParameters",tErrorLog_G)

2000 continue

end subroutine CheckParameters

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!



!subroutine calcCharge()
!
!! ! This has to be called AFTER the beam is matched and so forth
!
!if (qHardEdgeX) then
!    r_av = sig_av                 # Hard edged circle in x and y
!else
!    r_av = sqrt(2) * sig_av  # Gaussian dist in x and y
!end if
!
!tArea = pi * r_av**2.0_wp          # Tranverse beam area
!
!if (qFlatTopZ2) then
!    if (qRoundZ2) then
!        lArea = sqrt(2.0_wp*pi) * sigRoundz  &
!               + (sigz-(gExtEj_G*sigRoundz))     # flat top + gaussian
!    else
!        lArea = sigz                  # longitudinal integral over charge dist (flat top)
!    end if
!else
!    lArea = sqrt(2*pi) * sigz     # longitudinal integral over charge dist(gaussian)
!end if
!
!n_p = N / (tArea * lArea)              # Electron number density
!
!end subroutine calcCharge

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


!> Reject the smooth diffraction filter (qSmoothFilter) where there is no
!> filter cutoff for it to smooth. multiplyexp sets the cutoff to zero on a
!> periodic mesh of at most ~1 wave (sperwaves <= 1.1), and sFiltFrac <= 0
!> asks for none. The smooth filter is an erf window centred on the cutoff,
!> with the low band below it damped at a rate; at zero cutoff there is no
!> window and no low band, so its damping is off, and the zero-frequency field
!> the hard filter removes every step is left to build up (2.9x the field
!> energy on the CLARA single-slice deck). Rather than run a setup that cannot
!> mean what it says, stop before any work is done. Only a 3D run with
!> diffraction uses the filter.
!> @param[in] sFiltFrac High-pass cutoff, in units of the resonant frequency
!> @param[in] qOneD 1D run
!> @param[in] qDiffraction Diffraction on
!> @param[out] qOK False if the input is rejected

subroutine chkSmoothFilter(sFiltFrac, qOneD, qDiffraction, qOK)

  real(kind=wp), intent(in) :: sFiltFrac
  logical, intent(in) :: qOneD, qDiffraction
  logical, intent(out) :: qOK

  logical :: qNoCutoffMesh

  qOK = .true.
  if (.not. qSmoothFilter) return
  if (qOneD .or. (.not. qDiffraction)) return
  if (.not. noDiffFilterCutoff(fieldMesh == iPeriodic, sperwaves_G, sFiltFrac)) return

  qNoCutoffMesh = (fieldMesh == iPeriodic) .and. (sperwaves_G <= 1.1_wp)

  qOK = .false.

  if (tProcInfo_G%qRoot) then
    print "(a)", " ERROR: qSmoothFilter needs a diffraction filter cutoff, and this run has none:"
    if (qNoCutoffMesh) then
      print "(a,f0.3,a)", "   the periodic field mesh holds only ", sperwaves_G, &
            " waves (sperwaves <= 1.1), which turns the cutoff off."
    else
      print "(a)", "   sFiltFrac <= 0 asks for no cutoff."
    end if
    print "(a)", "   The smooth filter is a roll-off around the cutoff. With no cutoff there"
    print "(a)", "   is nothing to roll off, and the zero-frequency field the hard filter"
    print "(a)", "   removes is kept instead, so the result is not meaningful."
    print "(a)", "   For this setup use the hard filter: set qSmoothFilter = .false.."
  end if

  call log_error("qSmoothFilter needs a nonzero diffraction filter cutoff; this run "// &
                 "has none (periodic mesh with sperwaves <= 1.1, or sFiltFrac <= 0). "// &
                 "Use the hard filter: set qSmoothFilter = .false..", tErrorLog_G)

end subroutine chkSmoothFilter


!> True where the diffraction high-pass filter has no cutoff: the rule
!> multiplyexp applies (a periodic mesh of at most ~1 wave), or sFiltFrac <= 0.
!> @param[in] qPeriodic Periodic field mesh
!> @param[in] sperwaves Waves the periodic mesh holds
!> @param[in] sFiltFrac High-pass cutoff, in units of the resonant frequency

pure logical function noDiffFilterCutoff(qPeriodic, sperwaves, sFiltFrac)

  logical, intent(in) :: qPeriodic
  real(kind=wp), intent(in) :: sperwaves, sFiltFrac

  noDiffFilterCutoff = (qPeriodic .and. (sperwaves <= 1.1_wp)) .or. (sFiltFrac <= 0.0_wp)

end function noDiffFilterCutoff


!> Reject an iDiffHalo that cannot mean anything, before any work is done: a
!> negative width, or automatic (0) with the hard filter. Automatic takes the
!> width of the smooth filter's z2 kernel; the hard cut's kernel falls off only
!> as 1/distance, so it has no width to take. An explicit width with the hard
!> filter is allowed, with a warning at the first step. Only a 3D run with
!> diffraction and qDiffLocal uses iDiffHalo. Whether the width fits the mesh
!> depends on the decomposition, and is checked there (LocalDiff).
!> @param[in] qOneD 1D run
!> @param[in] qDiffraction Diffraction on
!> @param[out] qOK False if the input is rejected

subroutine chkDiffHalo(qOneD, qDiffraction, qOK)

  logical, intent(in) :: qOneD, qDiffraction
  logical, intent(out) :: qOK

  qOK = .true.
  if (.not. qDiffLocal) return
  if (qOneD .or. (.not. qDiffraction)) return

  if (iDiffHalo < 0_ip) then

    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: iDiffHalo = ", iDiffHalo, " is negative."
      print "(a)", "   It is a width in z2 nodes: set it above 0, or to 0 to have it chosen from"
      print "(a)", "   the filter's kernel width."
    end if
    call log_error("iDiffHalo must not be negative: set a width in z2 nodes, or 0 "// &
                   "for automatic.", tErrorLog_G)

  else if ((iDiffHalo == 0_ip) .and. (.not. qSmoothFilter)) then

    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qDiffLocal cannot choose the halo (iDiffHalo = 0) for the hard filter:"
      print "(a)", "   that filter's z2 kernel falls off only as 1/distance, so no width holds it."
      print "(a)", "   Set qSmoothFilter = .true., or give an explicit iDiffHalo > 0 and accept"
      print "(a)", "   the error, or run without qDiffLocal."
    end if
    call log_error("qDiffLocal with an automatic halo (iDiffHalo = 0) needs "// &
                   "qSmoothFilter = .true.; with the hard filter, set iDiffHalo > 0.", &
                   tErrorLog_G)

  end if

end subroutine chkDiffHalo


!> Reject the kz2-plane boundary absorber (qAbsorbKz2) on a temporal mesh. It
!> applies the boundary mask in (x, y, kz2), which needs a mask that does not
!> depend on z2, and a temporal mesh has an absorbing layer at one end of z2.
!> Reject it on a radial grid too: it damps by kx and ky, and that grid has its
!> own absorber.
!> @param[in] qOneD 1D run
!> @param[in] qDiffraction Diffraction on
!> @param[out] qOK False if the setup is rejected

subroutine chkAbsorbKz2(qOneD, qDiffraction, qOK)

  logical, intent(in) :: qOneD, qDiffraction
  logical, intent(out) :: qOK

  qOK = .true.
  if (.not. qAbsorbKz2) return
  if (qOneD .or. (.not. qDiffraction)) return

  if (qRadial_G) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qAbsorbKz2 cannot be used with qRadial = .true.: it works in kx and ky,"
      print "(a)", "   and the radial grid has its own absorber. Set qAbsorbKz2 = .false.."
    end if
    call log_error("qAbsorbKz2 is incompatible with qRadial = .true..", tErrorLog_G)
    return
  end if

  if (fieldMesh == iPeriodic) return

  qOK = .false.
  if (tProcInfo_G%qRoot) then
    print "(a)", " ERROR: qAbsorbKz2 needs a periodic field mesh (meshType = 1)."
    print "(a)", "   A temporal mesh also absorbs at one end of z2, which this absorber does"
    print "(a)", "   not do yet. Set qAbsorbKz2 = .false. for this run."
  end if
  call log_error("qAbsorbKz2 needs a periodic field mesh (meshType = 1); set it "// &
                 ".false. on a temporal mesh.", tErrorLog_G)

end subroutine chkAbsorbKz2


subroutine chkFldBnds(qF, qR, sig, sigEj, cen)

! Check Field Bounds
!
! If the front (or head) of the seed field in z2
! is < 0, shift to +ive z2, so that the front lies
! at z2=0.
!

  real(kind=wp), intent(in) :: sig, sigEj
  logical, intent(in) :: qF, qR
  real(kind=wp), intent(inout) :: cen

  real(kind=wp) :: start, tl, shft



!       Get Total Length (tl) of seed field


  if (qF) then

    if (qR) then

!     flat top w/ rounded edge:

      tl = sigEj * gExtEj_G  +  2.0_wp * sig

    else

!     Flat top only

      tl = 2.0_wp * sig

    end if

  else

!     Gaussian seed field case

    tl = sig * gExtEj_G

  end if

  start =  cen - tl / 2.0_wp


  if (start < 0.0_wp) then

    shft = 0.0_wp - start
    cen = cen + shft


  end if



end subroutine chkFldBnds















!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

subroutine check1D(qOneD, qDiffraction, qfocusing, iNodes)

! If 1D, make sure no diffraction or focusing is employed
!
! -Lawrence

  logical, intent(in) :: qOneD
  logical, intent(inout) :: qDiffraction, qfocusing
  integer(kind=ip), intent(inout) :: iNodes(:)

  if (qOneD) then

    qDiffraction = .false.
    qfocusing = .false.

    iNodes(iX_CG) = 1_IP
    iNodes(iY_CG) = 1_IP

  end if


end subroutine check1D

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

SUBROUTINE stpFSampleLens(iNodes,sWigglerLength,sLengthOfElm,qOneD,qOK)

  INTEGER(KIND=IP), INTENT(INOUT) :: iNodes(:)
  REAL(KIND=WP), INTENT(IN) :: sWigglerLength(:)
  LOGICAL, INTENT(IN) :: qOneD
  REAL(KIND=WP), INTENT(OUT) :: sLengthOfElm(:)
  LOGICAL, INTENT(OUT) :: qOK


  qOK = .FALSE.

  IF (qOneD) THEN

    iNodes(iX_CG) = 1_IP
    iNodes(iY_CG) = 1_IP

    sLengthOfElm(iX_CG) = 1.0_WP
    sLengthOfElm(iY_CG) = 1.0_WP

  ELSE

    IF (iNodes(iX_CG)==1_IP) THEN
      CALL log_error("The field in x is sampled with only one node...",tErrorLog_G)
      CALL log_error("...and you have not specified a 1D option in the input file.",tErrorLog_G)
      GOTO 1000
    END IF

    IF (iNodes(iY_CG)==1_IP) THEN
      CALL log_error("The field in x is sampled with only one node...",tErrorLog_G)
      CALL log_error("...and you have not specified a 1D option in the input file.",tErrorLog_G)
      GOTO 1000
    END IF

    sLengthOfElm(iX_CG) = sWigglerLength(iX_CG) / (iNodes(iX_CG) - 1_IP)
    sLengthOfElm(iY_CG) = sWigglerLength(iY_CG) / (iNodes(iY_CG) - 1_IP)

  END IF

  sLengthOfElm(iZ2_CG) = sWigglerLength(iZ2_CG) / real(iNodes(iZ2_CG) - 1_IP, kind=wp)

!     Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000 CALL log_error("Error in setupcalcs:stpFSampleLens",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE stpFSampleLens


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

!> Reject a 3D run with diffraction whose transverse field mesh is too narrow
!> for the absorbing boundary. Both absorbers in the diffraction step
!> (diffraction.f90: AbsorptionStep, and AbsorbRealSpace for qAbsorbRealSpace
!> or qDiffLocal) weight the field with getMask (masks.f90), whose x and y
!> profiles (Mask1D2, Maskf4) put a cos^2 layer nb = nTransBoundNodes_CG
!> nodes wide at each edge: nodes 1:nb and nx-nb+1:nx, falling to zero at
!> nodes nb and nx-nb+1, with the interior nb+1:nx-nb left alone. Below minTransNodes that interior
!> is empty and the mask is no longer what the code assumes:
!>
!>  - nx < nb: the layers index the node coordinates out of range (x(0) and
!>    below), so the mask, and every result, is built from whatever memory
!>    lies beside the array.
!>  - nb <= nx < 2nb - 1: the two layers overlap. The second assignment
!>    overwrites the first, giving a lopsided mask that covers the whole mesh
!>    and damps the field where the beam is (11-18% of the resonant-band
!>    energy lost on 21-node meshes, against none at 41).
!>  - 2nb - 1 <= nx <= 2nb: the layers meet with no node between them, and
!>    every node but the layers' own zeros is absorbing.
!>
!> None of these can mean what the input says, so the run stops before any
!> work is done. Whether a wider mesh leaves room enough for the radiation
!> depends on the radiation's width against sFModelLength, which no node
!> count settles; that is a choice of model length, as it is at any mesh size.
!> @param[in] iNodes Field nodes in x, y, z2
!> @param[in] qOneD 1D run
!> @param[in] qDiffraction Diffraction on
!> @param[out] qOK False if the mesh is rejected

subroutine chkTransBoundary(iNodes, qOneD, qDiffraction, qOK)

  integer(kind=ip), intent(in) :: iNodes(:)
  logical, intent(in) :: qOneD, qDiffraction
  logical, intent(out) :: qOK

  integer(kind=ip) :: nMin
  character(len=20) :: zMin

  qOK = .true.
  if (qOneD .or. (.not. qDiffraction)) return

  nMin = minTransNodes(nTransBoundNodes_CG)

  if ((iNodes(iX_CG) >= nMin) .and. (iNodes(iY_CG) >= nMin)) return

  qOK = .false.

  if (tProcInfo_G%qRoot) then
    print "(a)", " ERROR: the transverse field mesh is too narrow for the absorbing boundary:"
    print "(a,i0,a,i0,a)", "   iNumNodesX = ", iNodes(iX_CG), ", iNumNodesY = ", &
          iNodes(iY_CG), "."
    print "(a,i0,a)", "   Diffraction absorbs the field in a layer ", nTransBoundNodes_CG, &
          " nodes wide at each"
    print "(a,i0,a)", "   transverse edge, so the mesh needs at least ", nMin, &
          " nodes in x and in y"
    print "(a)", "   to leave any node between the layers. On a narrower mesh the layers"
    print "(a)", "   overlap, or run off the mesh, and damp the field where the beam is,"
    print "(a)", "   so the result is not meaningful."
    print "(a,i0,a)", "   Set iNumNodesX and iNumNodesY to at least ", nMin, &
          " (widening sFModelLengthX/Y"
    print "(a)", "   to keep the node spacing), or run without diffraction."
  end if

  write(zMin, "(i0)") nMin
  call log_error("Transverse field mesh too narrow for the absorbing boundary: "// &
                 "iNumNodesX and iNumNodesY must each be at least "//trim(zMin)// &
                 " for a 3D run with diffraction.", tErrorLog_G)

end subroutine chkTransBoundary


!> The fewest transverse field nodes, in x or in y, that hold an absorbing
!> layer nBound nodes wide at each edge with at least one node between them:
!> 2 nBound + 1. See chkTransBoundary.
!> @param[in] nBound Absorbing layer width at each edge, in nodes

pure integer(kind=ip) function minTransNodes(nBound)

  integer(kind=ip), intent(in) :: nBound

  minTransNodes = 2_ip * nBound + 1_ip

end function minTransNodes


!> Validate inputs for the cylindrical / radial transverse grid (qRadial).
!> Rejects incompatible options (1D, resume, Cartesian HDF5 field load),
!> invalid radial parameters, meshes too narrow for the radial absorbing
!> boundary, and the scaffolded DHT solver until it is implemented.

subroutine chkRadial(qOneD, qDiffraction, qResumeIn, qOK)

  logical, intent(in) :: qOneD, qDiffraction, qResumeIn
  logical, intent(out) :: qOK

  qOK = .true.
  if (.not. qRadial_G) return

  if (qOneD) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qRadial = .true. cannot be used with qOneD = .true.."
    end if
    call log_error("qRadial = .true. is incompatible with qOneD = .true..", tErrorLog_G)
    return
  end if

  if (qResumeIn) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qRadial = .true. does not yet support resuming from a dump (qResume)."
    end if
    call log_error("qRadial = .true. does not yet support qResume.", tErrorLog_G)
    return
  end if

  if (iFieldSeedType_G == iReadH5Field_G) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qRadial = .true. cannot read a Cartesian HDF5 field_file."
    end if
    call log_error("qRadial = .true. cannot read a Cartesian HDF5 field_file.", tErrorLog_G)
    return
  end if

  if (NR_G < 3_ip) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: iNumNodesR = ", NR_G, " must be at least 3."
    end if
    call log_error("iNumNodesR must be at least 3 when qRadial = .true..", tErrorLog_G)
    return
  end if

  if (iMaxAzimMode_G < 0_ip) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: iMaxAzimMode = ", iMaxAzimMode_G, " must be >= 0."
    end if
    call log_error("iMaxAzimMode must be >= 0 when qRadial = .true..", tErrorLog_G)
    return
  end if

  if (sRadialStretch_G < 1.0_wp) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,f0.4,a)", " ERROR: sRadialStretch = ", sRadialStretch_G, " must be >= 1.0."
    end if
    call log_error("sRadialStretch must be >= 1.0 when qRadial = .true..", tErrorLog_G)
    return
  end if

  if (iRadialBoundNodes_G < 0_ip) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: iRadialBoundNodes = ", iRadialBoundNodes_G, " must be >= 0."
    end if
    call log_error("iRadialBoundNodes must be >= 0.", tErrorLog_G)
    return
  end if

  if (iRadialCNSubsteps_G < 0_ip) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: iRadialCNSubsteps = ", iRadialCNSubsteps_G, " must be >= 0."
    end if
    call log_error("iRadialCNSubsteps must be >= 0.", tErrorLog_G)
    return
  end if

  if (iRadialCoreNodes_G == 0_ip) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: iRadialCoreNodes must be > 0 (or < 0 for automatic)."
    end if
    call log_error("iRadialCoreNodes must be > 0 or < 0 (automatic).", tErrorLog_G)
    return
  end if

  if (nspinDR >= 0_ip .and. (nspinDR < 2_ip .or. nspinDR > NR_G)) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a,i0,a)", " ERROR: nspinDR = ", nspinDR, &
            " must be < 0 (automatic) or between 2 and iNumNodesR (", NR_G, ")."
    end if
    call log_error("nspinDR must be < 0 (automatic) or in [2, iNumNodesR].", tErrorLog_G)
    return
  end if

  if (qDiffraction .and. (NR_G <= iRadialBoundNodes_G + 2_ip)) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a,i0,a)", " ERROR: iNumNodesR = ", NR_G, &
            " is too small for iRadialBoundNodes = ", iRadialBoundNodes_G, &
            " (need iNumNodesR >= iRadialBoundNodes + 3)."
    end if
    call log_error("Radial mesh too narrow for the absorbing boundary layer.", tErrorLog_G)
    return
  end if

  if (qAveraged_G .and. &
      any((iAvgHarmonics_G > 0_ip) .and. (mod(iAvgHarmonics_G, 2_ip) == 0_ip))) then
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: qRadial = .true. does not yet support even harmonics in averaged mode."
    end if
    call log_error("qRadial = .true. does not yet support even averaged harmonics.", tErrorLog_G)
    return
  end if

  select case (iRadialDiffMethod_G)
  case (iRadialDiffCN_CG)
    ! Crank-Nicolson finite-difference solver: supported
  case (iRadialDiffDHT_CG)
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a)", " ERROR: iRadialDiffMethod = 2 (Discrete Hankel Transform) is scaffolded"
      print "(a)", "   for a follow-up to UKFELs/Puffin#202 and is not yet implemented."
      print "(a)", "   Use iRadialDiffMethod = 1 (Crank-Nicolson) for now."
    end if
    call log_error("iRadialDiffMethod = 2 (DHT) is not yet implemented; use 1 (Crank-Nicolson).", &
                   tErrorLog_G)
  case default
    qOK = .false.
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a)", " ERROR: unknown iRadialDiffMethod = ", iRadialDiffMethod_G, &
            " (valid values: 1 = Crank-Nicolson, 2 = DHT [planned])."
    end if
    call log_error("Unknown iRadialDiffMethod.", tErrorLog_G)
  end select

end subroutine chkRadial


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


subroutine checkOscMag(sgammar, mag, nbeams)

  real(kind=wp), intent(in) :: sgammar, mag(:)
  integer(kind=ip), intent(in) :: nbeams

  integer(kind=ip) :: ii, error

  do ii = 1, nbeams

    if (sgammar <= mag(ii)) then

      PRINT*, "ERROR: Magnitude of beam oscillation is too large in beam number ", ii
      print*, "ERROR: Ensure magnitude of beam energy modulation is < gamma_r"

      call MPI_FINALIZE(error)
      STOP

    end if

  end do

end subroutine checkOscMag


!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

SUBROUTINE chkESampleLens(sLenEPulse,iNumElectrons,rho,qOneD,qOK)

!                 ARGUMENTS

  REAL(KIND=WP), INTENT(INOUT) :: sLenEPulse(:)
  REAL(KIND=WP), INTENT(IN) ::  rho
  INTEGER(KIND=IP), INTENT(OUT) :: iNumElectrons(:)
  LOGICAL, INTENT(IN) :: qOneD
  LOGICAL, INTENT(INOUT) :: qOK

!                 LOCAL ARGS

  INTEGER(KIND=IP) :: i
  REAL(KIND=WP) :: wlen, maxspcing, spcing

  qOK = .FALSE.

  if (qOneD) then
    iNumElectrons(iX_CG)  = 1_IP
    iNumElectrons(iY_CG)  = 1_IP
    iNumElectrons(iPX_CG) = 1_IP
    iNumElectrons(iPY_CG) = 1_IP
  end if

  wlen = 4.0_WP * pi * rho
  maxspcing = wlen / 1.0_WP

  spcing = sLenEPulse(iZ2_CG) / iNumElectrons(iZ2_CG)

!     Check sampling

  IF (spcing > maxspcing) THEN
    CALL log_error("Macroparticle spacing in z2 > 1/8th of resonant wavelength",tErrorLog_G)
    GOTO 1000
  END IF

  DO i= 1, SIZE(sLenEPulse)

    IF (sLenEPulse(i) <=0.0_WP .AND. iNumElectrons(i) > 1_IP) THEN
      CALL log_error("Negative or zero electron pulse length",tErrorLog_G)
      GOTO 1000
    END IF

    IF (iNumElectrons(i) < 1_IP) THEN
      CALL log_error("Number of electrons is less than 1 in one or more dimensions.",tErrorLog_G)
      GOTO 1000
    END IF

!     Check length of electron pulse is valid

    IF (iNumElectrons(i) == 1_IP) THEN
      sLenEPulse(i)=1.0_WP
    END IF

  END DO


!     Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000 CALL log_error("Error in setupcalcs:chkESampleLens",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE chkESampleLens

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


  subroutine checkRndEjLens(iNMP, eSamLen, sigs, nbeams)

    integer(kind=ip), intent(in) :: iNMP(:,:), nbeams
    real(kind=wp), intent(in) :: eSamLen(:,:), sigs(:,:)

    integer(kind=ip) :: inttypes(6_ip), ib
    real(kind=wp) :: gausslen

    do ib = 1, nBeams

      call getIntTypes(iNMP(ib,:), eSamLen(ib,:), sigs(ib,:), inttypes)

      if (inttypes(iZ2_CG) == iTopHatDistribution_CG) then

        if (qRndEj_G(ib)) then

          !    Check if there is enough room for the rounded edges
          gausslen = sSigEj_G(ib) * gExtEj_G

          if ((eSamLen(ib,iZ2_CG) - gausslen) <= 0) then

            print*, "ERROR:- electron beam model not long enough in z2 to include the &
                     &gaussian tails"
            call StopCode()
            stop

          end if

        end if

      end if

    end do


end subroutine checkRndEjLens




!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!




!> Checks specific to the period-averaged mode (qAveraged).  Any undulator
!> polarisation is accepted: the two Cartesian envelopes carry both helicities.
!>
!> Two kinds of check.  The first rejects inputs the mode cannot represent at
!> all - a resolved field read into an envelope array, or a pperp that still
!> carries the quiver.  Those would be silently wrong rather than obviously
!> wrong, which is the worst failure mode there is, so they are refused rather
!> than converted; converting them needs the dump metadata that would say which
!> mode wrote the file in the first place.
!>
!> The second warns where the mode's premise - that the ponderomotive phase
!> dtheta/dzbar = (1 - p2)/2rho is slow - is being stretched.  The envelope mesh
!> can hold roughly +/- 1/(2 lambdarPerCell) of the resonant frequency, so
!> anything detuned by more than that is outside the band the run can carry.
!> Every averaged run also gets a warning that the mode is experimental.
!>
!> nz2 is the mesh as calcSamples built it. The mesh asked for has already been
!> through chkAvgMesh; this catches what is only known once it is built, since
!> calcSamples lengthens a temporal mesh that is too short for the beam.

subroutine chkAveraged(qResume, nz2, freqf, sSigE, mag, qOK, qOneD)

  logical, intent(in) :: qResume
  integer(kind=ip), intent(in) :: nz2
  real(kind=wp), intent(in) :: freqf(:), sSigE(:,:), mag(:)
  logical, intent(out) :: qOK
  logical, intent(in), optional :: qOneD

  real(kind=wp) :: band, gap
  integer(kind=ip) :: i, hMax, nMin
  logical :: isOneD

  qOK = .true.
  isOneD = qOneD_G
  if (present(qOneD)) isOneD = qOneD

!     Harmonic bands (avgHarmonics) exist only in averaged mode, where each is
!     an envelope about its own carrier. Unaveraged, the mesh already resolves
!     every harmonic it can, so asking for them there means the input is not
!     doing what its author thinks.

  if (any(iAvgHarmonics_G /= 0_ip) .and. (.not. qAveraged_G)) then
    call log_error("avgHarmonics is only for averaged mode (qAveraged). The "// &
                   "unaveraged solver resolves the harmonics on its mesh "// &
                   "already; remove avgHarmonics, or set qAveraged.", tErrorLog_G)
    qOK = .false.
    return
  end if

  if (.not. qAveraged_G) return

  call chkAvgHarmonics(iAvgHarmonics_G, isOneD, hMax, qOK)

  if (sLambdarPerCell_G <= 0.0_wp) then
    call log_error("lambdarPerCell must be > 0 in averaged mode.", tErrorLog_G)
    qOK = .false.
    return          ! band below is meaningless without it
  end if

!     A mesh with no room for an envelope: no cell at all, or, on a temporal
!     mesh, one cell, whose two nodes are both ends of the mesh. One cell of a
!     periodic mesh is a single periodic cycle, and is allowed.

  nMin = 3_ip
  if (fieldMesh == iPeriodic) nMin = 2_ip

  if (nz2 < nMin) then
    if (tProcInfo_G%qRoot) then
      print "(a,i0,a,i0,a)", " ERROR: the averaged-mode field mesh has ", nz2, &
            " nodes in z2, and needs at least ", nMin, "."
      print "(a,f0.4,a)", "   lambdarPerCell = ", sLambdarPerCell_G, &
            " resonant wavelengths per cell is too"
      print "(a)", "   coarse for this mesh length. Lower lambdarPerCell, or lengthen the mesh."
    end if
    call log_error("Averaged mode (qAveraged): too few field nodes in z2. A "// &
                   "temporal mesh needs at least 3 and a periodic mesh at "// &
                   "least 2. Lower lambdarPerCell, or lengthen the mesh.", &
                   tErrorLog_G)
    qOK = .false.
  end if

!     Inputs the mode cannot represent

  if (qResume) then
    call log_error("Averaged mode (qAveraged) cannot resume from a dump "// &
                   "(qResume): the dumps carry no record of which solver mode "// &
                   "wrote them, so a resolved field and a quiver-carrying "// &
                   "pperp would be read back as an envelope and a slow "// &
                   "momentum.", tErrorLog_G)
    qOK = .false.
  end if

  if (iFieldSeedType_G == iReadH5Field_G) then
    call log_error("Averaged mode (qAveraged) cannot read a field from HDF5 "// &
                   "(field_file): the stored field resolves the carrier, and "// &
                   "the averaged mesh holds the envelope about it. Use a "// &
                   "seed_file, or demodulate the field first.", tErrorLog_G)
    qOK = .false.
  end if

  if ((iInputType_G == iReadH5_G) .or. (iInputType_G == iReadMASP_G)) then
    call log_error("Averaged mode (qAveraged) cannot read macroparticles from "// &
                   "HDF5 or MASP: their pperp still carries the undulator "// &
                   "quiver, and averaged mode expects only its slow part.", &
                   tErrorLog_G)
    qOK = .false.
  end if

!     Detuning beyond the envelope mesh's band

  band = 0.5_wp / sLambdarPerCell_G

  do i = 1, size(freqf)
    if (abs(freqf(i) - 1.0_wp) > band) then
      call log_error("A seed frequency (freqf) lies outside the band the "// &
                     "averaged field mesh can represent, roughly "// &
                     "1 +/- 1/(2 lambdarPerCell). Lower lambdarPerCell, or "// &
                     "do not use averaged mode for this seed.", tErrorLog_G)
      qOK = .false.
    end if
  end do

  if (.not. tProcInfo_G%qRoot) return

!   The mode itself is experimental: validated against the unaveraged solver
!   only for the cases in benchmark/averaged/README.md.  Said at every run,
!   since the source and the manual are not where most users would see it.

  print*, "WARNING: the period-averaged mode (qAveraged) is experimental. It ", &
          "has been validated against the unaveraged solver only for the ", &
          "cases in benchmark/averaged/README.md, and its inputs and outputs ", &
          "may change between versions. Confirm results against an ", &
          "unaveraged run before relying on them."

!     Warnings.  A beam spread over more than the band, or swinging across it,
!     has particles the single carrier does not describe well - it does not
!     make the run wrong so much as partly out of band.

!   Coarsening the mesh is the point of the mode, but it can be taken far
!   enough that the z2 mesh no longer gives every rank a slab.  Puffin is then
!   meant to duplicate the active region on every rank and carry on, and that
!   path is currently broken - for the unaveraged solver too, it just needs
!   more ranks to reach.  Warn rather than reject: on few enough ranks the run
!   is fine, and it is the only way to model a single periodic cycle.

  if ((fieldMesh == iPeriodic) .and. &
      (nz2 < 2_ip * int(tProcInfo_G%size, kind=ip))) then
    print*, "WARNING: this periodic field mesh has", nz2, "nodes in z2, fewer ", &
            "than 2 per rank, so Puffin duplicates it on every rank rather ", &
            "than slab-decomposing it. On a PERIODIC mesh that path is known ", &
            "to fail, and to corrupt the power output before it does; it ", &
            "fails unaveraged too, just at more ranks. Use fewer ranks, a ", &
            "smaller lambdarPerCell, or more sperwaves. Temporal meshes take ", &
            "the same path correctly and are not affected."
  end if

  do i = 1, size(mag)

!   The resonant wavelength goes as 1/gamma^2, so a relative energy offset of
!   e detunes the radiation by 2e.

    if (2.0_wp * abs(mag(i)) > band) then
      print*, "WARNING: beam ", i, " has an energy oscillation (mag) that ", &
              "detunes it by more than the averaged mesh band - a two-colour ", &
              "case needs more than the one carrier averaged mode has."
    else if (2.0_wp * real(hMax, kind=wp) * abs(mag(i)) > band) then
      print*, "WARNING: beam ", i, " has an energy oscillation (mag) that ", &
              "moves harmonic", hMax, " out of the averaged mesh band. The band ", &
              "is the same width for every harmonic, and a detuning grows with ", &
              "h; lower lambdarPerCell to carry it."
    end if

    if (2.0_wp * abs(sSigE(i, iGam_CG)) > band) then
      print*, "WARNING: beam ", i, " has an energy spread wider than the ", &
              "averaged mesh band; its tails are out of band."
    else if (2.0_wp * real(hMax, kind=wp) * abs(sSigE(i, iGam_CG)) > band) then
      print*, "WARNING: beam ", i, " has an energy spread wider than the ", &
              "averaged mesh band at harmonic", hMax, "; its tails are out ", &
              "of band there. Lower lambdarPerCell to carry them."
    end if

  end do

!   Each harmonic band's mesh holds h +/- band, the same absolute width for
!   every band, so once band is more than half the spacing between two carried
!   harmonics their meshes overlap.  Each band then radiates everything its
!   mesh holds with its own harmonic's coupling, and radiation in the overlap
!   is generated and counted in both.  For the odd bands 1, 3, 5 that is any
!   lambdarPerCell below 0.5.  Warn rather than stop: a run whose radiation
!   stays near the harmonics themselves puts little there, but nothing then
!   keeps it from doing so.

  if (qOK) then
    gap = getAvgBandGap(iAvgHarmonics_G)
    if (band > 0.5_wp * gap) then
      print*, "WARNING: the avgHarmonics bands overlap at this lambdarPerCell. ", &
              "Each band's mesh holds its harmonic +/- 1/(2 lambdarPerCell) = +/-", &
              band, " of the resonant frequency, more than half the spacing ", &
              gap, " between carried bands, so radiation in the overlap is ", &
              "generated and counted in more than one band. Use lambdarPerCell ", &
              "of at least", 1.0_wp / gap, ", or remove avgHarmonics."
    end if
  end if

end subroutine chkAveraged


!> Averaged mode: reject a z2 mesh whose cells are longer than what they have
!> to hold. Runs before calcSamples, on the lengths asked for, because
!> calcSamples rounds a periodic mesh to a whole number of cells: one shorter
!> than half a cell is left with no cells, and one between half a cell and a
!> cell is stretched to a cell, so 3 waves at lambdarPerCell = 4 would run as 4.
!>
!>  - Periodic mesh: at least one cell long. The length asked for is sperwaves,
!>    or sFModelLengthZ2 if that is not set, as in calcSamples. The beam fills
!>    the mesh, so its own length is not checked.
!>  - Temporal mesh: each simple beam at least one cell long. A shorter one has
!>    no slowly varying envelope on that mesh. The mesh length is not checked
!>    here, as calcSamples lengthens it to fit the beam; chkAveraged checks the
!>    result. Beams read from dist files are described there, not by sLenBeam.
!>
!> @param[in] sLenMesh sFModelLengthZ2, scaled
!> @param[in] sLenBeam Length of each beam in z2, scaled
!> @param[in] rho FEL parameter
!> @param[out] qOK False if the mesh is rejected

subroutine chkAvgMesh(sLenMesh, sLenBeam, rho, qOK)

  real(kind=wp), intent(in) :: sLenMesh, sLenBeam(:), rho
  logical, intent(out) :: qOK

! Lengths equal to a cell on paper can fall short of it by rounding

  real(kind=wp), parameter :: tol = 1.0e-9_wp

  real(kind=wp) :: lamr, waves
  integer(kind=ip) :: i

  qOK = .true.
  if (.not. qAveraged_G) return

  if (sLambdarPerCell_G <= 0.0_wp) then
    if (tProcInfo_G%qRoot) print "(a,f0.4,a)", " ERROR: lambdarPerCell = ", &
      sLambdarPerCell_G, ", and must be > 0 in averaged mode (qAveraged)."
    call log_error("lambdarPerCell must be > 0 in averaged mode.", tErrorLog_G)
    qOK = .false.
    return
  end if

  lamr = 4.0_wp * pi * rho

  if (fieldMesh == iPeriodic) then

    waves = sperwaves_G
    if (waves < 0.0_wp) waves = sLenMesh / lamr

    if (waves < sLambdarPerCell_G * (1.0_wp - tol)) then
      if (tProcInfo_G%qRoot) then
        print "(a)", " ERROR: the periodic field mesh is shorter than one averaged-mode cell:"
        print "(a,f0.4,a,f0.4,a)", "   it is ", waves, &
              " resonant wavelengths long, and lambdarPerCell = ", &
              sLambdarPerCell_G, "."
        print "(a)", "   Lower lambdarPerCell, or raise sperwaves (or sFModelLengthZ2)."
      end if
      call log_error("Averaged mode (qAveraged): the periodic field mesh is "// &
                     "shorter than one z2 cell. Lower lambdarPerCell, or raise "// &
                     "sperwaves (or sFModelLengthZ2).", tErrorLog_G)
      qOK = .false.
    end if

  else if (iInputType_G == iGenHom_G) then

    do i = 1, size(sLenBeam)

      waves = sLenBeam(i) / lamr
      if (waves >= sLambdarPerCell_G * (1.0_wp - tol)) cycle

      if (tProcInfo_G%qRoot) then
        print "(a,i0,a)", " ERROR: beam ", i, " is shorter than one averaged-mode field cell:"
        print "(a,f0.4,a,f0.4,a)", "   it is ", waves, &
              " resonant wavelengths long, and lambdarPerCell = ", &
              sLambdarPerCell_G, "."
        print "(a)", "   Lower lambdarPerCell, or use the unaveraged solver for a beam this short."
      end if
      call log_error("Averaged mode (qAveraged): a beam is shorter than one z2 "// &
                     "field cell. Lower lambdarPerCell, or use the unaveraged "// &
                     "solver.", tErrorLog_G)
      qOK = .false.

    end do

  end if

end subroutine chkAvgMesh


!> The smallest spacing, in harmonic number, between the bands averaged mode
!> carries: the fundamental and each harmonic in harm (zero entries unused,
!> the rest already checked by chkAvgHarmonics to be distinct harmonics of 2
!> or more).  Each band's mesh holds h +/- 1/(2 lambdarPerCell), so the
!> bands overlap once that half-width exceeds half of this.  huge with no
!> harmonic bands, when there is nothing to overlap.

pure function getAvgBandGap(harm) result(gap)

  integer(kind=ip), intent(in) :: harm(:)
  real(kind=wp) :: gap

  integer(kind=ip) :: i, j

  gap = huge(1.0_wp)

  do i = 1, size(harm)

    if (harm(i) == 0_ip) cycle

    gap = min(gap, real(abs(harm(i) - 1_ip), kind=wp))

    do j = i + 1, size(harm)
      if (harm(j) == 0_ip) cycle
      gap = min(gap, real(abs(harm(i) - harm(j)), kind=wp))
    end do

  end do

end function getAvgBandGap


!> The harmonic bands asked for with avgHarmonics: distinct integers of 2 or
!> more, zero entries unused. The fundamental is always carried, so 1 is
!> rejected rather than silently dropped. Even harmonics couple only off axis
!> through both slow transverse momentum and transverse field slopes, so they
!> are allowed in 3D and rejected in 1D where there is no transverse field
!> slope (UKFELs/Puffin#155 part B). hMax is the highest band, 1 with none.

subroutine chkAvgHarmonics(harm, qOneD, hMax, qOK)

  integer(kind=ip), intent(in) :: harm(:)
  logical, intent(in) :: qOneD
  integer(kind=ip), intent(out) :: hMax
  logical, intent(inout) :: qOK

  integer(kind=ip) :: i

  hMax = 1_ip

  do i = 1, size(harm)

    if (harm(i) == 0_ip) cycle

    if (harm(i) < 2_ip) then
      call log_error("avgHarmonics lists the harmonics carried beside the "// &
                     "fundamental, so each must be 2 or more. The "// &
                     "fundamental is always carried.", tErrorLog_G)
      qOK = .false.
    else if (qOneD .and. (mod(harm(i), 2_ip) == 0_ip)) then
      call log_error("avgHarmonics cannot carry even harmonics in 1D: an even "// &
                     "harmonic has no on-axis coupling and needs the 3D "// &
                     "transverse field slope.", tErrorLog_G)
      qOK = .false.
    else if (count(harm(:i-1) == harm(i)) > 0) then
      call log_error("avgHarmonics lists the same harmonic twice.", tErrorLog_G)
      qOK = .false.
    else
      hMax = max(hMax, harm(i))
    end if

  end do

end subroutine chkAvgHarmonics


!> Averaged mode: warn for each undulator module whose resonance leaves the
!> band the envelope mesh can hold, roughly 1 +/- 1/(2 lambdarPerCell) of the
!> carrier.  The carrier is fixed by the main-input undulator; a module
!> detuned through alpha, or tapered, moves its own resonance (that of an
!> electron at the reference energy, getAvgResonanceShift) off it, and
!> radiation there is attenuated, then aliased, by the coarse mesh.  The
!> alpha range is the taper's over the module's main section, as initUndulator
!> sets it up; the end ramps take alpha to 0 but only switch the coupling on
!> and off.  Only warns - a seed or the beam can still put the radiation
!> where the mesh holds it.  With harmonic bands (avgHarmonics) a shift s
!> moves harmonic h by h s while its band is no wider, so a module whose
!> fundamental is in band can still take the highest band out; that is warned
!> about too.  Runs after the lattice file is read, which chkAveraged does
!> not.  nOut is the number of modules warned about, for either reason.

subroutine chkAvgLattice(lattice, frame, qUndEnds, nOut)

  type(tLatticeElements), intent(in) :: lattice
  type(tFELFrame), intent(in) :: frame
  logical, intent(in) :: qUndEnds
  integer(kind=ip), intent(out) :: nOut

  real(kind=wp) :: band, gap, modLen, alpha0, alpha1, s0, s1, sMax
  real(kind=wp) :: cx, cy, uMinus, uPlus, fp
  integer(kind=ip) :: i, hMax

  nOut = 0_ip

  if (.not. qAveraged_G) return
  if (sLambdarPerCell_G <= 0.0_wp) return     ! chkAveraged has rejected it

  band = 0.5_wp / sLambdarPerCell_G
  gap = getAvgBandGap(iAvgHarmonics_G)
  hMax = max(1_ip, maxval(iAvgHarmonics_G))   ! chkAveraged has checked them

  do i = 1, size(lattice%und_field)

    call getAvgUndAmps(lattice%und_type(i), lattice%und_ux(i), lattice%und_uy(i), &
                       cx, cy)
    call getAvgPolarisation(cx, cy, uMinus, uPlus, fp)

    modLen = real(lattice%und_nsteps(i), kind=wp) * lattice%und_delta_z(i)
    if (qUndEnds) modLen = modLen - 16.0_wp * pi * frame%rho

    alpha0 = lattice%und_field(i)
    alpha1 = alpha0 + lattice%und_taper(i) * max(modLen, 0.0_wp)

    s0 = getAvgResonanceShift(alpha0, fp, frame)
    s1 = getAvgResonanceShift(alpha1, fp, frame)

!   The shift falls monotonically with alpha^2, so it is largest at an end of
!   the taper, or at alpha = 0 if the taper passes through it.

    sMax = max(abs(s0), abs(s1))
    if (alpha0 * alpha1 < 0.0_wp) sMax = max(sMax, abs(getAvgResonanceShift(0.0_wp, fp, frame)))

    if (sMax > band) then

      nOut = nOut + 1_ip

      if (tProcInfo_G%qRoot) then
        print*, "WARNING: undulator module ", i, " (alpha ", alpha0, " to ", alpha1, &
                ") is resonant at ", 1.0_wp + s0, " to ", 1.0_wp + s1, &
                " of the averaged carrier frequency, outside the band ", &
                "1 +/- 1/(2 lambdarPerCell) = 1 +/- ", band, " that the ", &
                "averaged field mesh can hold. Radiation at its own resonance ", &
                "will be attenuated and aliased. Use lambdarPerCell below ", &
                0.5_wp / sMax, ", or run unaveraged."
      end if

    else if (real(hMax, kind=wp) * sMax > band) then

      nOut = nOut + 1_ip

      if (tProcInfo_G%qRoot) then
        print*, "WARNING: undulator module ", i, " (alpha ", alpha0, " to ", alpha1, &
                ") is resonant at ", 1.0_wp + s0, " to ", 1.0_wp + s1, &
                " of the averaged carrier frequency. That is inside the ", &
                "fundamental's band, but moves harmonic", hMax, " by up to", &
                real(hMax, kind=wp) * sMax, " of the carrier, outside its band of ", &
                "+/-", band, ". Its radiation at its own resonance there will be ", &
                "attenuated and aliased."
        if (real(hMax, kind=wp) * sMax > 0.5_wp * gap) then
          print*, "No lambdarPerCell holds it: that needs one below ", &
                  0.5_wp / (real(hMax, kind=wp) * sMax), ", and the bands ", &
                  "overlap below ", 1.0_wp / gap, ". Drop that harmonic from ", &
                  "avgHarmonics, or run unaveraged."
        else
          print*, "Use lambdarPerCell below ", 0.5_wp / (real(hMax, kind=wp) * sMax), &
                  ", drop that harmonic from avgHarmonics, or run unaveraged."
        end if
      end if

    end if

  end do

end subroutine chkAvgLattice



SUBROUTINE chkFSampleLens(iNodes,sWigglerLength,sLengthOfElm,rho,qOK)

!                  ARGUMENTS

  INTEGER(KIND=IP), INTENT(IN) :: iNodes(:)
  REAL(KIND=WP), INTENT(IN) :: sWigglerLength(:), sLengthOfElm(:),rho
  LOGICAL, INTENT(OUT) :: qOK

!                  LOCAL ARGS

  INTEGER(KIND=IP) :: i
  REAL(KIND=WP) :: wlen,maxspcing

  qOK = .FALSE.

  wlen = 4.0_WP * pi * rho
  maxspcing = wlen / 8.0_WP

!     Check got nodes set in every direction

  DO i = 1, SIZE(iNodes)

    IF (iNodes(i) <= 0_IP) THEN
      CALL log_error("Number of nodes <=0 in one or more dimensions",tErrorLog_G)
      GOTO 1000
    END IF

  END DO

!     Check length of elements in field are valid

  DO i = 1, SIZE(sLengthOfElm)

    IF(sLengthOfElm(i) <= 0_IP) THEN
      CALL log_error("Length of elements <=0 in one or more dimensions.",tErrorLog_G)
      GOTO 1000
    END IF

!     Averaged mode stores an envelope rather than the carrier, so the mesh
!     need not resolve the resonant wavelength - coarsening it is the point.

    IF ((sLengthOfElm(iZ2_CG) > maxspcing) .and. (.not. qAveraged_G)) THEN
      CALL log_error("Length of field elements > 1/8th of resonant wavelength in z2.",tErrorLog_G)
      GOTO 1000
    END IF

  END DO

!     Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000 CALL log_error("Error in setupcalcs:chkFSampleLens",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE chkFSampleLens

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

SUBROUTINE checkIntSampling(sStepSize,nSteps,sLengthOfElm,qSwitches,qOK)

!                 ARGUMENTS

  REAL(KIND=WP), INTENT(IN) :: sStepSize,sLengthOfElm(:)
  INTEGER(KIND=IP), INTENT(IN) :: nSteps
  LOGICAL, INTENT(IN) :: qSwitches(:)
  LOGICAL, INTENT(OUT) :: qOK

  qOK = .FALSE.

!     Check if the stepsize is OK

  IF(sStepSize <= 0.0_WP) THEN
    CALL log_error("Step size <=0.",tErrorLog_G)
    GOTO 1000
  END IF

  !IF (qSwitches(iFieldEvolve_CG)) THEN

    !IF( sStepSize >= (0.5_WP * sLengthOfElm(iZ2_CG))) THEN
      !CALL Error_log('The integration step size is too large.',tErrorLog_G)
      !GOTO 1000
    !END IF

  !END IF

  IF(nSteps <= 0_IP) THEN
    CALL log_error("Number of steps <=0.",tErrorLog_G)
    GOTO 1000
  END IF

!     If nsteps not set then set to one Raleigh length

!  IF (nSteps <= 0_IP) THEN

!    nSteps = CEILING((sSigE(iX_CG)**2 &
!      / (2.0_WP *srho)) / sStepSize)

!  END IF

!     Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000 CALL log_error("Error in setupcalcs:checkIntSampling",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE checkIntSampling

!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


SUBROUTINE checkFreeParams(srho,saw,sgammar,f_x,f_y,qOK)

  REAL(KIND=WP), INTENT(IN) :: srho,saw,sgammar,f_x,f_y
  LOGICAL, INTENT(OUT) :: qOK

  qOK = .FALSE.

!     Check got valid value for rho

  IF (srho <= 0.0_WP) THEN
    CALL log_error("Parameter rho <=0.",tErrorLog_G)
    GOTO 1000
  END IF

!     Check got valid value for aw and gamma

  IF (saw <= 0.0_WP) THEN
    CALL log_error("Parameter saw <=0.",tErrorLog_G)
    GOTO 1000
  END IF

  IF (sgammar <= 0.0_WP) THEN
    CALL log_error("Parameter gamma_r <= 0.",tErrorLog_G)
    GOTO 1000
  END IF

!     Check got valid value for fx or fy

  IF (.NOT. (f_x==1.0_WP .OR. f_y==1.0_WP)) THEN
    CALL log_error("Either fx OR fy must be 1.",tErrorLog_G)
    GOTO 1000
  END IF

!     Set error flag and exit

  qOK = .TRUE.

  GOTO 2000

1000 CALL log_error("Error in setupcalcs:checkFreeParams",tErrorLog_G)

2000 CONTINUE

END SUBROUTINE checkFreeParams

end module checks
