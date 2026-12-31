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
!> Main top-level Puffin program. Calls setup routines, then loops around
!> undulator lattice elements, propagating the field and electron beam through
!> each.
!> @param sZ Propagation distance in z through the undulator.
!> @param qOKL Error flag

module puffin_mod
   implicit none (type, external)
private

public :: puffin_main

contains
   subroutine puffin_main(input_file_name, qOK)
      use transforms, only: tProcInfo_G, WP, IP
      use lattice, only: iUnd, iChic, iDrift, iQuad, iModulation, iElmType, disperse, &
        driftsection, quad, bmodulation
      use Setup, only: init, cleanup
      use undulator, only: undsection
      use Globals, only: tInitData_G, ModNum, ioutInfo_G, qResume_G
      use IO, only: tErrorLog_G, log_error
      use GlobalTypes, only: tSimulationContext
      use write_adapter, only: wr_cho
      use ParallelSetUp, only: Get_time
      use mpi, only: mpi_barrier

      implicit none (type, external)

      character(1024_IP), intent(in) :: input_file_name
      logical, intent(out) :: qOK
      real(kind=wp)    :: sZ, szl
      integer(kind=ip) :: iL, iLst, error
      logical          :: qOKL

      ! Single simulation context — owns all types, passed to all element routines
      type(tSimulationContext) :: ctx

      qOK = .false.
!           Read in data file and initialize system

      call init(input_file_name, sZ, ctx, qOKL)
      if (.not. qOKL) then
         call log_error("Error during initialization", tErrorLog_G)
         print*, "Error during initialization, check error log for details, ", tErrorLog_G%zFileName
         goto 1000
      end if

      ! ctx is fully populated by init() — no further Populate calls needed here.

      call Get_time(ctx%integration%time_start)

      if ((tProcInfo_G%qRoot) .and. (ioutInfo_G>0)) print*," starting simulation... "
      if (tProcInfo_G%qRoot) OPEN(UNIT=137,FILE="rec.out",STATUS="REPLACE",FORM="FORMATTED")
      if (tProcInfo_G%qRoot) WRITE(137,*) " starting..... "

!!!!!!!!!!!!!!!!!!!!!!!  BEGIN INTEGRATION !!!!!!!!!!!!!!!!!!!!!!!!

      iLSt = 1_ip
      if (qresume_G) iLst = tInitData_G%iL

      do iL = iLst, modNum

         if (iElmType(iL) == iUnd) then
            if ((tProcInfo_G%qRoot) .and. (ioutInfo_G > 0)) then
               print*, "Simulating undulator module", ctx%lattice%current_und_index
            end if

            call UndSection(iL, sZ, ctx, qOKL)

            if (.not. qOKL) then
               call cleanup(sZ)
               close(UNIT=137,STATUS="KEEP")
               goto 1000
            end if

         else if (iElmType(iL) == iQuad) then

            call Quad(iL, ctx)

         else if (iElmType(iL) == iChic) then

            call disperse(iL, sZ, ctx)

         else if (iElmType(iL) == iDrift) then

            call driftSection(iL, sZ, ctx)
!     FOR WRITING AFTER EACH DRIFT
!    szl = 0.0_wp
!    call wr_cho(sZ, szl, &
!                0_ip, iCsteps, modNum, iWriteNthSteps, &
!                iIntWriteNthSteps, 0_ip, .true., .true., qOKL)

         else if (iElmType(iL) == iModulation) then

            call BModulation(iL, ctx)

         end if

      end do

      if (ctx%flags%dump_at_end) then
         szl = 0.0_wp
         call wr_cho(sZ, szl, ctx, modNum, .true., .true., qOKL)
      end if

      call cleanup(sZ)   !     Clear arrays and stucts used during integration

      close(UNIT=137,STATUS="KEEP")

!     Don't return until every rank's output is on disk. The integrated file is
!     written by rank 0 alone, after the collective part of the dump, so without
!     this the other ranks can return - and a caller such as the e2e tests can
!     look for that file - while rank 0 is still writing it.

      call mpi_barrier(tProcInfo_G%comm, error)

      qOK = .true.
      goto 2000     !       Exit

1000  call log_error("Error in Main",tErrorLog_G)
      print*,"Error in Main"
      print*, "Check error log file for details, ",tErrorLog_G%zFileName

2000  continue

      if (tProcInfo_G%qRoot .and. qOK) print*,"Exited successfully"

   end subroutine puffin_main

end module puffin_mod
