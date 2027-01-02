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
!> Module for calculating Fourier Transforms, and interfacing with FFTW.


module transforms

use puffin_mpiInfo, only: tProcInfo_G, ip
use puffin_fftwInfo, only: tTransInfo_G, fftw_alloc_complex, FFTW_BACKWARD, fftw_destroy_plan, &
  FFTW_ESTIMATE, FFTW_FORWARD, fftw_free, FFTW_MEASURE, fftw_mpi_execute_dft, fftw_mpi_init, &
  fftw_mpi_local_size_3d, fftw_mpi_plan_dft_3d
use puffin_fftw3, only: fftw_plan_many_dft, fftw_execute_dft
!use FFTW_Constants
use Globals, only: NX_G, NY_G, NZ2_G, sLengthOfElmX_G, sLengthOfElmY_G, sLengthOfElmZ2_G, kx_G, &
  ky_G, kz2_loc_G, fieldMesh, iPeriodic, ioutInfo_G, qDiffraction_G, WP, pi, iX_CG, iY_CG, iZ2_CG, &
  qRadial_G, NR_G, nModes_G
use IO, only: tErrorLog_G, log_error
use ParallelSetUp, only: getGathArrs
use mpi, only: MPI_ALLGATHER, MPI_ALLTOALLV, MPI_DOUBLE_PRECISION, MPI_INTEGER

use, intrinsic :: iso_c_binding, only: C_DOUBLE_COMPLEX, c_f_pointer, C_INT, C_INTPTR_T, C_PTR, &
  C_SIZE_T
implicit none (type, external)
private

public :: Afftw, cleartransformplans, getkvalues, gettransformplans4fel, IP, pi, tProcInfo_G, &
           tr_time_e, tr_time_s, transform, transform_radialz2, tTransInfo_G, WP


!INCLUDE 'fftw3-mpi.f03'

real(kind=wp) :: tr_time_s, tr_time_e
type(C_PTR) :: cdata
complex(C_DOUBLE_COMPLEX), pointer :: Afftw(:,:,:)

! Global 1D z2 FFT state for cylindrical / radial grids (qRadial_G).
! On 1 rank, rplanF/rplanB run in-place on Afftw(NR_G, nModes_G, N) directly.
! On >1 ranks, MPI_ALLTOALLV transposes (ntrh, loc_nz2) <-> (N, locTr) so each
! rank runs serial unit-stride 1D FFTs of length N (working for any N, even
! prime, and keeping loc_nz2 / loc_z2_start identical to Cartesian).
logical, save :: qRadialFFTInit = .false.
integer(kind=ip), save :: rNz2 = 0_ip, rNtrh = 0_ip, rLocTr = 0_ip
type(C_PTR), save :: rPencilPtr, rplanF, rplanB
complex(C_DOUBLE_COMPLEX), pointer, save :: Apencil(:,:) => null()
integer, allocatable, save :: rZ2Starts(:), rZ2Counts(:), rTrStarts(:), rTrCounts(:)
integer, allocatable, save :: rSndCnt(:), rSndDsp(:), rRcvCnt(:), rRcvDsp(:)
complex(C_DOUBLE_COMPLEX), allocatable, save :: rSndBuf(:), rRcvBuf(:)


!INCLUDE 'mpif.h'

contains


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Top-level subroutine to create FFTW plans for Puffin. The subroutine
!> decides whether to call the 1D or 3D FFTW plan creation routines.
!> @param[in] nnodes Integer array of length 3, containing the number of
!> nodes in the radiation field nodes in x, y, and z2, corresponding to
!> element 1, 2, and 3 of the array respectively.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine getTransformPlans4FEL(nnodes,qmeasure,qOK)

  implicit none (type, external)

  integer(kind=ip), intent(in) :: nnodes(3)
  logical, intent(in) :: qmeasure
  logical, intent(out) :: qOK

!                 LOCAL ARGS
!
! qOKL - Local Logical error checker.

  logical :: qOKL

!                   Begin

  qOK = .FALSE.

!     Determine if 1D or 3D transform is needed

  if (nnodes(iX_CG) == 1 .and. nnodes(iY_CG) == 1) then
     tTransInfo_G%qOneD = .true.
     !CALL getTransformPlans_OneD(nnodes(iZ2_CG),qOKL)
     qOKL = .true.
  else
     tTransInfo_G%qOneD = .false.
     call getTransformPlans_MultiD(nnodes,3,qmeasure,qOKL)
  end if

  if (.not. qOKL) goto 1000

  qOK = .true.
  goto 2000

1000  call log_error("Error in transforms:getTransformPlans4FEL",tErrorLog_G)

2000 continue

end subroutine getTransformPlans4FEL


!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Subroutine to create 3-dimensional forward
!> and backward FFTW-MPI plans for Fourier transforms
!> of data of a specified size, and get the sizes of
!> the local data distribution before and after the
!> transform.
!> @param[in] sizes Integer array of length 3,
!> containing the number of nodes in the field
!> mesh in x, y and z2, respectively. (Use
!> the number of nodes in x and y = 1 if nDims = 1)
!> @param[in] nDims Number of dimensions in the field
!> mesh.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine getTransformPlans_MultiD(sizes,nDims,qMeasure,qOK)

  implicit none (type, external)

!
!                  ARGUMENTS
!
! sizes       IN   Array of size (3) describing the
!                  number of field nodes in x, y,
!                  and z2 respectively
! qOK         OUT  Error flag

  integer, intent(in) :: sizes(3)
  integer, intent(in) :: nDims
  logical, intent(in) :: qMeasure
  logical, intent(out) :: qOK


  integer(C_INTPTR_T) :: L, M, N, local_N, local_j_offset, &
                         alloc_local


!                         Begin

  qOK = .FALSE.


!                  Init FFTW-MPI

  call fftw_mpi_init()

  if (qRadial_G) then
    L = int(NR_G, C_INTPTR_T)
    M = int(nModes_G, C_INTPTR_T)
  else
    L = int(sizes(iX_CG), C_INTPTR_T)
    M = int(sizes(iY_CG), C_INTPTR_T)
  end if
  if (fieldMesh == iPeriodic) then
    N = int(sizes(iZ2_CG)-1_ip, C_INTPTR_T)
  else
    N = int(sizes(iZ2_CG), C_INTPTR_T)
  end if


!      Get the local sizes for the distribution of the transform data.


  tTransInfo_G%qMeasure = qMeasure

  alloc_local = fftw_mpi_local_size_3d(N, M, L, &
                                    tProcInfo_G%comm, &
                                    local_N, local_j_offset)


  tTransInfo_G%loc_nz2 = int(local_N, kind=ip)

  tTransInfo_G%loc_z2_start = &
                   int(local_j_offset, kind=ip)

  tTransInfo_G%total_local_size = &
                   int(alloc_local, kind=ip)


!     Allocate data

  cdata = fftw_alloc_complex(alloc_local)

!     Assign to fortran pointer

  call c_f_pointer(cdata, Afftw, [L,M,local_N])



!     Create plans

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 1)) then
    print*, "Creating FFTW3 plans"
  end if

  if (qDiffraction_G) then
    if (qRadial_G) then
      call initRadialZ2FFT(int(N, kind=ip), int(L * M, kind=ip), qMeasure)
    else if (qMeasure) then

      tTransInfo_G%fplan = fftw_mpi_plan_dft_3d(N, M, L, &
                            Afftw, Afftw, tProcInfo_G%comm, &
                            FFTW_FORWARD, FFTW_MEASURE)


      tTransInfo_G%bplan = fftw_mpi_plan_dft_3d(N, M, L, &
                            Afftw, Afftw, tProcInfo_G%comm, &
                            FFTW_BACKWARD, FFTW_MEASURE)

    else

      tTransInfo_G%fplan = fftw_mpi_plan_dft_3d(N, M, L, &
                            Afftw, Afftw, tProcInfo_G%comm, &
                            FFTW_FORWARD, FFTW_ESTIMATE)


      tTransInfo_G%bplan = fftw_mpi_plan_dft_3d(N, M, L, &
                            Afftw, Afftw, tProcInfo_G%comm, &
                            FFTW_BACKWARD, FFTW_ESTIMATE)


    end if
  end if

  if ((tProcInfo_G%qroot) .and. (ioutInfo_G > 1)) then
    print*, "Created FFTW3 plans"
    print*,  ""
    print*, "***********************"
  end if

  qOK = .true.
  goto 2000

      call log_error("Error in transforms:getTransformPlans_MultiD",tErrorLog_G)

2000 continue

end subroutine getTransformPlans_MultiD

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Top-level subroutine to clear the FFTW transform
!> plans from memory. It chooses whether to call
!> the equivalent 1D or 3D routines.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine clearTransformPlans(qOK)

  implicit none (type, external)

  logical, intent(out) :: qOK

!                     LOCAL ARGS
!
! qOKL       Local error flag

  logical :: qOKL

!                      Begin

  qOK = .false.

!     Identify 1D or 3D case and call appropriate subroutine

  if (tTransInfo_G%qOneD) then
!     call clearTransformPlans_OneD(qOKL)
    qOKL = .true.
  else
    call clearTransformPlans_ThreeD(qOKL)
  end if

  if (.not. qOKL) goto 1000

! Set error flag and exit

  qOK = .true.

  goto 2000

1000  call log_error("Error in transforms:clearTransformPlans",tErrorLog_G)

2000 continue

end subroutine clearTransformPlans




!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Subroutine to delete the 3D FFTW plans from
!> memory.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine clearTransformPlans_ThreeD(qOK)

  implicit none (type, external)
!
! Subroutine to destroy multi-dimensional FFTW plans.
! Calls FFTW supplied subroutine.
!
!           ARGUMENTS
!
! qOK            error flag; .false. if error occurs
!
  logical, intent(out)  :: qOK

!                  Begin
  qOK = .false.


!       multi-D fftw plan deallocation

  if (qRadial_G) then
    call clearRadialZ2FFT()
  else if (qDiffraction_G) then
    call fftw_destroy_plan(tTransInfo_G%fplan)
    call fftw_destroy_plan(tTransInfo_G%bplan)
  end if

  call fftw_free(cdata)

  qOK = .TRUE.

  goto 2000

      call log_error("Error in transforms:clearTransformPlans_ThreeD",tErrorLog_G)

2000 continue

end subroutine clearTransformPlans_ThreeD

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Top-level subroutine to call a FFTW transform.
!> This subroutine chooses whether to call a
!> 3D or a 1D tranform (can be backwards or
!> forwards transform).
!> @param[in] plan C pointer to FFTW3 plan.
!> @param[inout] local_in Real array containing the
!> untransformed field on input, and output as
!> the fourier transformed field. Should be distrbuted
!> amongst MPI ranks according to the FFTW3-MPI
!> layout specified in the planning stage.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine Transform(plan, &
     local_in, &
     qOK)

  implicit none (type, external)

  type(C_PTR), intent(inout) :: plan

  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: local_in(:,:,:)

  logical, intent(out) :: qOK

!                 LOCAL ARGS
!
!       qOKL                  Local error flag

  logical :: qOKL

!                     Begin

  qOK = .FALSE.

!       Select 1D or 3D case and execute transform

  if (tTransInfo_G%qOneD) then
     !call Transform_OneD(plan,work,local_in,qOKL)
  else
     call Transform_MultiD(plan,local_in,qOKL)
  end if

  if (.not. qOKL) goto 1000

!              Set error flag and exit

  qOK = .TRUE.

  goto 2000

1000  call log_error("Error in transforms:Transform",tErrorLog_G)

2000 continue

end subroutine Transform

!******************************************************

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Subroutine to perform the FFTW3 transform,
!> on the input array, according to the supplied
!> FFTW3 plan.
!> @param[in] plan C pointer to FFTW3 plan.
!> @param[inout] local_in Real array containing the
!> untransformed field on input, and output as
!> the fourier transformed field. It is NOT  transposed,
!> and is returned in normal order. See FFTW3 manual
!> for details.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine Transform_MultiD(plan, local_in, qOK)

  implicit none (type, external)

  type(C_PTR), intent(inout) :: plan

  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: local_in(:,:,:)

  logical, intent(out) :: qOK


!                       Begin

  qOK = .FALSE.

!            Perform fourier transform

  call fftw_mpi_execute_dft(plan, local_in, local_in)

!              Set error flag and exit

  qOK = .true.

  goto 2000

      call log_error("Error in transforms:Transform_MultiD",tErrorLog_G)

2000 continue

end subroutine Transform_MultiD

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> This subroutine calculates the k-vectors
!> at the field mesh nodes in x, y and z2
!> in Fourier space. These are global arrays,
!> and are not input or output. They are \f$ \bar{k}_x \f$,
!> \f$ \bar{k}_y \f$ and \f$ \bar{k}_{z2} \f$ used in the
!> diffraction step equation described in the Puffin manual.
!> the FFT's are performed in parallel with MPI, distrbuted across
!> the \f$ \bar{z}_2 \f$ dimension, and the !> \f$ \bar{k}_{z2} \f$
!> vectors are thus distributed amongst MPI ranks accordingly.
!> This subroutine also calculates the parallel
!> layout of the field data for the transform steps
!> for the purposes of MPI_allgathering. The layout
!> is stored in the recvs and displs arrays (see MPI
!> documentation, especially the recvs and displs arrays
!> typically used in MPI_ALLGATHERV, etc).
!> @param[inout] recvs Integer array of length equal to
!> the number of MPI ranks being used. Blank on
!> input, on output it describes the array
!> 'recieve counts.' Describes parallel field layout
!> for Fourier transform step. See MPI documentation,
!> especially MPI_ALLGATHERV etc.
!> @param[inout] displs Integer array of length equal to
!> the number of MPI ranks being used. Blank on
!> input, on output it describes the array
!> 'displacements' on each MPI rank. Describes parallel
!> field layout for Fourier transform step. See MPI
!> documentation, especially MPI_ALLGATHERV etc.
!> @param[out] qOK Logical error flag, == .true.
!> for successful completion of subroutine.

subroutine GetKValues(recvs,displs,qOK)

  implicit none (type, external)

  integer(kind=ip),intent(inout) :: recvs(:),displs(:)
  logical, intent(out) :: qOK

!                   Local vars

  integer(kind=ip)  :: maxx, maxy, maxz2, i
  integer(kind=ip), dimension(:), allocatable  :: nx
  integer(kind=ip), dimension(:), allocatable  :: ny
  integer(kind=ip), dimension(:), allocatable  :: nz2
  real(KIND=WP)  :: slengthX, sLengthY,sLengthZ2, pi
  integer(kind=ip) :: loc_z2_start, loc_nz2, nz2LOR
  integer(kind=ip) :: trans

!                      Begin

  qOK = .FALSE.

  pi=4.0_WP*atan(1.0_WP)

!         Calculate the Full length along x,y,z2

  slengthX  =  real((NX_G),KIND=WP) * sLengthOfElmX_G
  slengthY  =  real((NY_G),KIND=WP) * sLengthOfElmY_G
  if (fieldMesh == iPeriodic) then
    slengthZ2 =  real((NZ2_G-1_ip),KIND=WP) * sLengthOfElmZ2_G
  else
    slengthZ2 =  real((NZ2_G),KIND=WP) * sLengthOfElmZ2_G
  end if

! Calculate maximum x, y and z2 values for the n arrays
! Arrays go from (0:N/2-1) then (-N/2:-1)

  maxx = ceiling(real(NX_G, kind=wp) / 2.0_wp)
  maxy = ceiling(real(NY_G, kind=wp) / 2.0_wp)
  if (fieldMesh == iPeriodic) then
    maxz2 = ceiling(real(NZ2_G-1_ip, kind=wp) / 2.0_wp)
  else
    maxz2 = ceiling(real(NZ2_G, kind=wp) / 2.0_wp)
  end if

!         Calculate nx, ny and nz2 values...
!         nx and ny are calculated in full by all
!         processes.
!         nz2 is calculated locally in segments

!              If 1D  use transpose order.
  if ( tTransInfo_G%qOneD) then
    loc_z2_start = tTransInfo_G%loc_z2_start_aft_trans
    loc_nz2 = tTransInfo_G%loc_nz2_aft_trans
  else if (qRadial_G) then
    loc_z2_start = tTransInfo_G%loc_z2_start
    loc_nz2 = tTransInfo_G%loc_nz2
  else
!       If not use normal order tranforms and get kx and ky
    loc_z2_start = tTransInfo_G%loc_z2_start
    loc_nz2 = tTransInfo_G%loc_nz2

    allocate(nx(0:NX_G-1))
    allocate(ny(0:NY_G-1))

    do i = 0,NX_G-1
      if ( i >= maxx ) then
        nx(i) = i - NX_G
      else
        nx(i) = i
      end if
    end do

    do i = 0,NY_G-1
      if (i >= maxy ) then
        ny(i) = i - NY_G
      else
        ny(i) = i
      end if
    end do

    kx_G=2.0_WP * pi * real(nx, kind=wp) / sLengthX
    ky_G=2.0_WP * pi * real(ny, kind=wp) / sLengthY
    deallocate(nx,ny)
  end if

!     Kz2 vals calculated in parallel according to FFTW distribution

  nz2LOR = nZ2_G
  if (fieldMesh == iPeriodic) nz2LOR = nZ2_G-1_ip

  if (loc_nz2/=0) then
    allocate(nz2(0:loc_nz2-1))
    do i = 0,loc_nz2-1
      if ( loc_z2_start + i >= maxz2) then
        nz2(i) = loc_z2_start + i - nz2LOR
      else
        nz2(i) = loc_z2_start + i
      end if
    end do

    kz2_loc_G=2.0_WP*pi*real(nz2, kind=wp) / sLengthZ2

    deallocate(nz2)
  end if

!        Get gathering arrays for global all_to_all operations

  if (qRadial_G) then
    trans = NR_G * nModes_G
  else
    trans = NX_G * NY_G
  end if
  call getGathArrs(trans*tTransInfo_G%loc_nz2,recvs,displs)

!              Set error flag and exit

  qOK = .true.

  goto 2000

      call log_error("Error in transforms:GetKValues",tErrorLog_G)

2000 continue

end subroutine GetKValues


!> Set up the global 1D z2 FFT plans (and MPI transpose buffers when running
!> on >1 rank) for cylindrical / radial grids.

subroutine initRadialZ2FFT(nz2Glob, ntrh, qMeasure)

  integer(kind=ip), intent(in) :: nz2Glob, ntrh
  logical, intent(in) :: qMeasure

  integer :: nproc, me, p, ierr, mine(2), flag
  integer(C_INT) :: nArr(1), howmanyC, strideC, distC
  integer :: base, rem, totSnd, totRcv

  rNz2 = nz2Glob
  rNtrh = ntrh
  nproc = tProcInfo_G%size
  me = tProcInfo_G%rank
  flag = merge(FFTW_MEASURE, FFTW_ESTIMATE, qMeasure)
  nArr(1) = int(rNz2, C_INT)

  if (nproc == 1) then
    rLocTr = ntrh
    howmanyC = int(ntrh, C_INT)
    strideC = howmanyC
    distC = 1_C_INT
    rplanF = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                Afftw, nArr, strideC, distC, &
                                Afftw, nArr, strideC, distC, &
                                FFTW_FORWARD, flag)
    rplanB = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                Afftw, nArr, strideC, distC, &
                                Afftw, nArr, strideC, distC, &
                                FFTW_BACKWARD, flag)
    qRadialFFTInit = .true.
    return
  end if

  allocate(rZ2Starts(0:nproc-1), rZ2Counts(0:nproc-1))
  allocate(rTrStarts(0:nproc-1), rTrCounts(0:nproc-1))
  allocate(rSndCnt(0:nproc-1), rSndDsp(0:nproc-1))
  allocate(rRcvCnt(0:nproc-1), rRcvDsp(0:nproc-1))

  mine = [int(tTransInfo_G%loc_z2_start), int(tTransInfo_G%loc_nz2)]
  call MPI_ALLGATHER(mine(1), 1, MPI_INTEGER, rZ2Starts, 1, MPI_INTEGER, tProcInfo_G%comm, ierr)
  call MPI_ALLGATHER(mine(2), 1, MPI_INTEGER, rZ2Counts, 1, MPI_INTEGER, tProcInfo_G%comm, ierr)

  base = int(ntrh) / nproc
  rem = mod(int(ntrh), nproc)
  do p = 0, nproc - 1
    rTrCounts(p) = base + merge(1, 0, p < rem)
    if (p == 0) then
      rTrStarts(p) = 0
    else
      rTrStarts(p) = rTrStarts(p - 1) + rTrCounts(p - 1)
    end if
  end do

  rLocTr = int(rTrCounts(me), kind=ip)

  totSnd = 0
  totRcv = 0
  do p = 0, nproc - 1
    ! Complex counts (multiply by 2 when passing to MPI_DOUBLE_PRECISION)
    rSndCnt(p) = 2 * rTrCounts(p) * rZ2Counts(me)
    rSndDsp(p) = totSnd
    totSnd = totSnd + rSndCnt(p)

    rRcvCnt(p) = 2 * rTrCounts(me) * rZ2Counts(p)
    rRcvDsp(p) = totRcv
    totRcv = totRcv + rRcvCnt(p)
  end do

  allocate(rSndBuf(max(1, totSnd / 2)), rRcvBuf(max(1, totRcv / 2)))

  if (rLocTr > 0_ip) then
    rPencilPtr = fftw_alloc_complex(int(rNz2 * rLocTr, C_SIZE_T))
    call c_f_pointer(rPencilPtr, Apencil, [rNz2, rLocTr])
    howmanyC = int(rLocTr, C_INT)
    strideC = 1_C_INT
    distC = int(rNz2, C_INT)
    rplanF = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                Apencil, nArr, strideC, distC, &
                                Apencil, nArr, strideC, distC, &
                                FFTW_FORWARD, flag)
    rplanB = fftw_plan_many_dft(1_C_INT, nArr, howmanyC, &
                                Apencil, nArr, strideC, distC, &
                                Apencil, nArr, strideC, distC, &
                                FFTW_BACKWARD, flag)
  end if

  qRadialFFTInit = .true.

end subroutine initRadialZ2FFT


!> Destroy the radial 1D z2 FFT plans and release transpose buffers.

subroutine clearRadialZ2FFT()

  if (.not. qRadialFFTInit) return

  if (rLocTr > 0_ip) then
    call fftw_destroy_plan(rplanF)
    call fftw_destroy_plan(rplanB)
  end if

  if (associated(Apencil)) then
    call fftw_free(rPencilPtr)
    nullify(Apencil)
  end if

  if (allocated(rZ2Starts)) deallocate(rZ2Starts, rZ2Counts, rTrStarts, rTrCounts)
  if (allocated(rSndCnt)) deallocate(rSndCnt, rSndDsp, rRcvCnt, rRcvDsp)
  if (allocated(rSndBuf)) deallocate(rSndBuf, rRcvBuf)

  rLocTr = 0_ip
  qRadialFFTInit = .false.

end subroutine clearRadialZ2FFT


!> Execute the global 1D z2 FFT on Afftw(NR_G, nModes_G, loc_nz2) in place.

subroutine Transform_RadialZ2(qForward, local_in)

  logical, intent(in) :: qForward
  complex(C_DOUBLE_COMPLEX), pointer, intent(inout) :: local_in(:,:,:)

  integer :: nproc, me, p, ierr
  integer(kind=ip) :: iz, itr, ir, im, idx, t0, nt, z0, nz, locNz2

  nproc = tProcInfo_G%size
  me = tProcInfo_G%rank

  if (nproc == 1) then
    if (qForward) then
      call fftw_execute_dft(rplanF, local_in, local_in)
    else
      call fftw_execute_dft(rplanB, local_in, local_in)
    end if
    return
  end if

  locNz2 = tTransInfo_G%loc_nz2

  ! 1. Pack (ir, im, iz) by destination transverse partition p
  idx = 0_ip
  do p = 0, nproc - 1
    t0 = int(rTrStarts(p), kind=ip)
    nt = int(rTrCounts(p), kind=ip)
    if (nt == 0_ip .or. locNz2 == 0_ip) cycle
    do iz = 1_ip, locNz2
      do itr = 1_ip, nt
        im = (t0 + itr - 1_ip) / NR_G + 1_ip
        ir = mod(t0 + itr - 1_ip, NR_G) + 1_ip
        idx = idx + 1_ip
        rSndBuf(idx) = local_in(ir, im, iz)
      end do
    end do
  end do

  ! 2. All-to-all transpose into z2-contiguous pencils Apencil(1:rNz2, 1:rLocTr)
  call MPI_ALLTOALLV(rSndBuf, rSndCnt, rSndDsp, MPI_DOUBLE_PRECISION, &
                     rRcvBuf, rRcvCnt, rRcvDsp, MPI_DOUBLE_PRECISION, &
                     tProcInfo_G%comm, ierr)

  if (rLocTr > 0_ip) then
    idx = 0_ip
    do p = 0, nproc - 1
      z0 = int(rZ2Starts(p), kind=ip)
      nz = int(rZ2Counts(p), kind=ip)
      if (nz == 0_ip) cycle
      do iz = 1_ip, nz
        do itr = 1_ip, rLocTr
          idx = idx + 1_ip
          Apencil(z0 + iz, itr) = rRcvBuf(idx)
        end do
      end do
    end do

    ! 3. Local unit-stride 1D z2 FFTs on every transverse column owned by this rank
    if (qForward) then
      call fftw_execute_dft(rplanF, Apencil, Apencil)
    else
      call fftw_execute_dft(rplanB, Apencil, Apencil)
    end if

    ! 4. Pack pencils back by original z2 owner p
    idx = 0_ip
    do p = 0, nproc - 1
      z0 = int(rZ2Starts(p), kind=ip)
      nz = int(rZ2Counts(p), kind=ip)
      if (nz == 0_ip) cycle
      do iz = 1_ip, nz
        do itr = 1_ip, rLocTr
          idx = idx + 1_ip
          rRcvBuf(idx) = Apencil(z0 + iz, itr)
        end do
      end do
    end do
  end if

  ! 5. Transpose back to z2-slab layout local_in(NR_G, nModes_G, loc_nz2)
  call MPI_ALLTOALLV(rRcvBuf, rRcvCnt, rRcvDsp, MPI_DOUBLE_PRECISION, &
                     rSndBuf, rSndCnt, rSndDsp, MPI_DOUBLE_PRECISION, &
                     tProcInfo_G%comm, ierr)

  idx = 0_ip
  do p = 0, nproc - 1
    t0 = int(rTrStarts(p), kind=ip)
    nt = int(rTrCounts(p), kind=ip)
    if (nt == 0_ip .or. locNz2 == 0_ip) cycle
    do iz = 1_ip, locNz2
      do itr = 1_ip, nt
        im = (t0 + itr - 1_ip) / NR_G + 1_ip
        ir = mod(t0 + itr - 1_ip, NR_G) + 1_ip
        idx = idx + 1_ip
        local_in(ir, im, iz) = rSndBuf(idx)
      end do
    end do
  end do

end subroutine Transform_RadialZ2

end module Transforms
