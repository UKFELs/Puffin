! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

module undulator



!  use paratype
!  use ParallelSetUp
!  use globals
!  use TransformInfoType
!  use stiffness

! use FFTW_Constants

use pdiff, only: diffractim, WP, IP, tProcInfo_G
!use sddsPuffin
use lattice, only: correcttrans, matchout, matchin, initundulator
use RK4int, only: rk4par, allact_rk4_arrs, deallact_rk4_arrs, inner2outerenv, outer2innerenv
!use dumpFiles
use write_adapter, only: writeim, qwriteq, iStep
use ParaField, only: getlocalfieldindices, inner2outer, outer2inner, getinnode
use GlobalTypes, only: tSimulationContext, tRK4Workspace
use averaging, only: getAvgBufferPqSq
use AdapterGlobals, only: PopulateIntegrationStateFromGlobals, UpdateGlobalsFromIntegrationState, &
  PopulateUndulatorFromGlobals, UpdateGlobalsFromUndulator
use Globals, only: qResume_G
use ParallelSetUp, only: Get_time
use IO, only: tErrorLog_G, log_error
use mpi, only: mpi_barrier


implicit none (type, external)
private

public :: undsection



contains


  subroutine UndSection(iM, sZ, ctx, qOK)

! -----------------------------------------------------------------------
! Remaining globals used in UndSection that CANNOT be removed yet.
! These are read or written by deep callees via `use Globals` / `use lattice`,
! so removing them requires threading types through callee signatures.
!
! Variable        | Why it remains global
! ----------------|------------------------------------------------------
! n2col / n2col0  | Modified by wiggler_taper callees mid-loop
!
! Infrastructure globals (not candidates for migration):
! tProcInfo_G     | MPI communicator/rank info, used in 67+ locations
! -----------------------------------------------------------------------

    implicit none (type, external)

! iM   - Which lattice module is this?
! sZ   - zbar position through the machine
! ctx  - simulation context owned by puffin_main
! qOK  - .false. if the module could not be completed; the run must then stop

    integer(kind=ip), intent(in) :: iM
    real(kind=wp), intent(inout) :: sZ
    type(tSimulationContext), intent(inout) :: ctx
    logical, intent(out) :: qOK


! Local args

    integer(kind=ip) :: iSteps4Diff, igoes
    real(kind=wp) :: szl, locTimeSt, locEndTime
    logical :: qDiffrctd
    logical :: qOKL
    integer(kind=ip) :: drstart, stepsLeft
    real(kind=wp) :: dzdS, dzdF, dzd
    logical :: qDWrDone
    integer :: error
    logical :: qResuming
    real(kind=wp) :: pqSqBuff

!   RK4 scratch, plus the inner-mesh copy of the field. Local rather than part
!   of ctx: its lifetime is the field layout, and keeping it a sibling of ctx
!   means calls such as upd8a never pass a subobject of ctx alongside ctx.

    type(tRK4Workspace) :: work

  qOK = .false.

  call Get_time(locTimeSt)

!     Need to match into undulator

  call initUndulator(ctx%lattice%current_und_index, sZ, szl, ctx%frame, ctx%und)

! Populate integration state from globals set by initUndulator

  call PopulateIntegrationStateFromGlobals(ctx%integration)

! Populate per-element undulator parameters from globals set by initUndulator

  call PopulateUndulatorFromGlobals(ctx%und)

! pqSqBuff is the quiver |pperp|^2 the field buffers must allow for, since in
! averaged mode it is not in the stored pperp (see calcBuff) - zero otherwise.

  pqSqBuff = 0.0_wp

  if (ctx%flags%period_averaged) pqSqBuff = getAvgBufferPqSq(ctx%und)

  qResuming = qResume_G

  if (qResuming) then

    ctx%integration%start_step = ctx%init_data%iStep
    ctx%lattice%cumulative_steps = ctx%init_data%iCSteps
    sz = ctx%init_data%zbarTotal
    szl = ctx%init_data%zbarlocal
    ctx%integration%z_inter = ctx%init_data%Zbarinter
    ctx%mesh%highpass_filter_gr = ctx%init_data%igwr

  else

    ctx%integration%start_step = 0_ip  ! ...TEMP...

!   In averaged mode pperp holds only its slow part, so the beam is not given
!   the undulator's quiver momentum on entry (nor has it removed on exit).

    if ((.not. ctx%und%model_undulator_ends) .and. (.not. ctx%flags%period_averaged)) then
      call matchIn(szl, ctx%frame, ctx%und%n2col)
    end if

  end if

  qDiffrctd = .false.

  if (ctx%integration%start_step==1_IP) then

    ctx%integration%count = 0_IP

  else

    ctx%integration%count = mod(ctx%integration%start_step-1_IP, &
                                ctx%output%write_nth_steps)

  end if


  call layoutField(ctx%integration%redistribution_length*2.0_wp)


  iSteps4Diff = nint(ctx%integration%diffraction_step_size / ctx%integration%step_size)

!     #####
!     Begin integration through undulator

! if resuming, work out where we are on the diffraction part...
! will need to do first half step since writes are done on COMPLETED
! split-steps.

if (qResuming) then
  if (ctx%flags%diffraction) then

    drstart = ctx%integration%start_step - mod(ctx%integration%start_step,isteps4diff)

    if (drstart == ctx%integration%total_steps) then

      dzdS = 0.0_wp

    else

      if ((drstart + isteps4diff) <= ctx%integration%total_steps) then

        dzdS = real(isteps4diff,kind=wp) * ctx%integration%step_size / 2.0_wp

      else if ((drstart + isteps4diff) > ctx%integration%total_steps) then

        stepsLeft = ctx%integration%total_steps - drstart
        dzdS = real(stepsLeft,kind=wp)*ctx%integration%step_size / 2.0_wp

      end if

    end if

! If this write was done on a diffraction stage,
! need to diffract

    if (dzdS > 0.0_wp) then

      if (mod(ctx%integration%start_step,isteps4diff) == 0_ip) then

        call diffractIM(dzdS, qDiffrctd, qOKL, ctx)

      end if

    end if

  end if

else  ! if not resuming, just do first half diffraction step

  if (ctx%flags%diffraction) then

    dzdS = real(isteps4diff, kind=wp) * ctx%integration%step_size / 2.0_wp

    call diffractIM(dzdS, qDiffrctd, qOKL, ctx)

!    nextDiff = nextDiff + diffStep

  end if

end if

!   First step of split-step method:- field diffraction only

  call mpi_barrier(tProcInfo_G%comm, error)

  call allact_rk4_arrs(ctx%field, work)


  igoes = 0_ip

  qDWrDone = .false.


  ctx%integration%current_step = ctx%integration%start_step

  do


    ctx%integration%current_step = ctx%integration%current_step + 1_ip

    if (ctx%integration%current_step > ctx%integration%total_steps) exit

    ctx%lattice%cumulative_steps = ctx%lattice%cumulative_steps + 1_ip

!   Second half of split step method: electron propagation
!                    and field driving.

    if (ctx%flags%electrons_evolve .OR. ctx%flags%field_evolve &
             .OR. ctx%flags%electron_field_coupling) then

      igoes = 1_ip
      do
        call rk4par(sZl, ctx%integration%step_size, qDiffrctd, ctx, work)

!         Test the step before the count: the step after the third
!         rearrangement may well have worked.

        if (ctx%flags%parallel_arrays_ok) exit
        if (igoes>3_ip) exit

        call deallact_rk4_arrs(ctx%field, work, qKeep=.true.)
        if (.not. ctx%flags%inner_xy_ok) then
          call getInNode(ctx%flags)
          ctx%flags%inner_xy_ok = .true.
        else if (igoes > 1_ip) then
          ! Overran the z2 buffer straight after laying it out for these
          ! very electron positions. The same rounding can only fail the
          ! same way, so size the buffer exactly from here on - see calcBuff.
          ctx%field%qExactBuff = .true.
        end if
        call layoutField(ctx%integration%redistribution_length)
        ctx%flags%parallel_arrays_ok = .true.
        call allact_rk4_arrs(ctx%field, work)
        ctx%flags%inner_xy_ok = .true.
        igoes = igoes + 1_ip
      end do

    end if


    if (.not. ctx%flags%parallel_arrays_ok) exit

!                  Increment z position
!       (we now have solution at zbar + sStepsize)

    sZl = sZl + ctx%integration%step_size
    sZ = ctx%und%z_taper_start + szl
    ctx%integration%z_inter = ctx%integration%z_inter + ctx%integration%step_size


!   diffract field to complete diffraction step

    if (ctx%flags%diffraction) then

      if ((mod(ctx%integration%current_step,isteps4diff) == 0_ip) .or. &
          (ctx%integration%current_step == ctx%integration%total_steps))  then

!        call deallact_rk4_arrs(ctx%field, work)

        call inner2OuterEnv(work%in_r, work%in_i, ctx%field)

        dzdF = dzdS  ! Finishing last diffraction step
                     ! - must be indentical size

! Start of next diffraction step is this ->
! dzdS = either 0, steps4diff*dz / 2, or stepsLeft*dz / 2

        if (ctx%integration%current_step == ctx%integration%total_steps) then

          dzdS = 0.0_wp

        else

          if ((ctx%integration%current_step + isteps4diff) <= ctx%integration%total_steps) then

            dzdS = real(isteps4diff,kind=wp)*ctx%integration%step_size / 2

          else if ((ctx%integration%current_step + isteps4diff) > ctx%integration%total_steps) then

            stepsLeft = ctx%integration%total_steps - ctx%integration%current_step
            dzdS = real(stepsLeft,kind=wp)*ctx%integration%step_size / 2

          end if

        end if

        if (.not. qWriteq(ctx%integration%current_step, ctx%lattice%cumulative_steps, &
                          ctx%output%write_nth_steps, ctx%output%write_nth_steps_intermediate, &
                          ctx%integration%total_steps)) then

        ! if not writing then we can do the last half of the
        ! last diffraction step and the first half of the next
        ! in the same step...

          dzd = dzdF + dzdS

          call diffractIM(dzd, qDiffrctd, qOKL, ctx)
          call outer2InnerEnv(work%in_r, work%in_i, ctx%field)
        else

        ! If writing in this step, then we need to first
        ! finish the last diffraction step, and THEN write,
        ! and then start the next diffraction step.

          call diffractIM(dzdF, qDiffrctd, qOKL, ctx)  ! Finish diffraction step
          call writeIM(sZ, sZl, ctx, iM, qOKL)   ! Write data
          ! Start new diffraction step
          if (dzdS > 0.0_wp) call diffractIM(dzdS, qDiffrctd, qOKL, ctx)
          call outer2InnerEnv(work%in_r, work%in_i, ctx%field)
          qDWrDone = .true.

        end if
      end if
    end if  ! end diffraction step

!                   Write result to file

  ctx%integration%count = ctx%integration%count + 1_IP

    if (qWriteq(ctx%integration%current_step, ctx%lattice%cumulative_steps, &
                ctx%output%write_nth_steps, ctx%output%write_nth_steps_intermediate, &
                ctx%integration%total_steps)) then

      if (.not. qDWrDone) then

        ! if not already written in diffraction step

        call inner2OuterEnv(work%in_r, work%in_i, ctx%field)

        call writeIM(sZ, sZl, ctx, iM, qOKL)

      else

        qDWrDone = .false.  ! reset

      end if

    end if


  call Get_time(locEndTime)

  if ((tProcInfo_G%QROOT ) .and. (ctx%output%output_info_level > 1)) then
    print*," finished step ",ctx%lattice%cumulative_steps, &
           ctx%integration%current_step, locEndTime - ctx%integration%time_start
    WRITE(137,*) " finished step ",ctx%lattice%cumulative_steps, &
                 ctx%integration%current_step, locEndTime - ctx%integration%time_start
  end if



  if (mod(ctx%lattice%cumulative_steps, ctx%integration%redistribution_step) == 0) then

    call deallact_rk4_arrs(ctx%field, work, qKeep=.true.)
    call layoutField(ctx%integration%redistribution_length)
    call allact_rk4_arrs(ctx%field, work)

  end if

  end do

  call deallact_rk4_arrs(ctx%field, work)


  if (.not. ctx%flags%parallel_arrays_ok) then

    if (tProcInfo_G%qRoot) print*, "Tried rearranging 3 times..."
    if (tProcInfo_G%qRoot) print*, "...didnt work, so stopping..."
    if (ctx%flags%inner_xy_ok) then
      call log_error("Electrons overran the parallel field buffer in z2, and " // &
                     "redistributing did not make room - try a larger sRedistLen", &
                     tErrorLog_G)
    else
      call log_error("Electrons left the inner transverse mesh, and " // &
                     "redistributing did not make room for them", tErrorLog_G)
    end if
    qOK = .false.
    return

  end if

  if ((.not. ctx%und%model_undulator_ends) .and. (.not. ctx%flags%period_averaged)) then
    call matchOut(sZ, ctx%frame, ctx%und%n2col)
  end if

  call correctTrans()  ! correct transverse motion at undulator exit

  ctx%lattice%current_und_index = ctx%lattice%current_und_index + 1_ip
  qResume_G = .false.

  if ((tProcInfo_G%QROOT ) .and. (ctx%output%output_info_level > 0)) then
    print*," Finished undulator module in ", locEndTime-locTimeSt, "seconds"
  end if

  call UpdateGlobalsFromIntegrationState(ctx%integration)
  call UpdateGlobalsFromUndulator(ctx%und)

  qOK = .true.

contains

! Lay out the parallel field for the next stretch of integration. In averaged
! mode the buffers must allow for the quiver |pperp|^2 that pperp no longer
! holds; otherwise the call is exactly the unaveraged one.

  subroutine layoutField(sdz)

    real(kind=wp), intent(in) :: sdz

    if (ctx%flags%period_averaged) then
      call getLocalFieldIndices(sdz, ctx%flags, ctx%frame, ctx%field, pqSqBuff)
    else
      call getLocalFieldIndices(sdz, ctx%flags, ctx%frame, ctx%field)
    end if

  end subroutine layoutField

end subroutine UndSection


end module undulator
