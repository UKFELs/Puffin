program puffin

    use puffin_mod, only: puffin_main
    use puffin_kinds, only: ip
    use IO, only: tErrorLog_G
    use MPI, only: MPI_FINALIZE, MPI_INIT_THREAD, MPI_THREAD_FUNNELED
    use puffin_mpiInfo, only: tProcInfo_G

    implicit none (type, external)

    character(1024_IP) :: input_file_name
    integer(KIND=IP)    :: error, provided
    logical :: qOK

!     Read in input file name
!     (input on command line as variable at runtime)

    call getarg(1,input_file_name)
    call MPI_INIT_THREAD(MPI_THREAD_FUNNELED, provided, error)
    call puffin_main(input_file_name, qOK)
    if (.not. qOK) then
      if (tProcInfo_G%qroot) print*, "Puffin simulation failed, check error log for details, ", &
                                      tErrorLog_G%zFileName
    else
      if (tProcInfo_G%qroot) print*, "Puffin simulation completed"
    end if
    call MPI_FINALIZE(error)

!     A failed run (a setup check that rejected the input deck, say) must not
!     look like a successful one to a batch scheduler or script: exit non-zero.

    if (.not. qOK) error stop 1

end program puffin
