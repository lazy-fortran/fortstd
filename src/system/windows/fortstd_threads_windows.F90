module fortstd_threads_windows
#ifdef FORTSTD_WINDOWS
#ifndef FORTSTD_SERIAL
    !! Threads of Windows.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: host_thread_start, host_thread_join, host_claim, host_unclaim, host_in_openmp
    public :: host_lock_take, host_lock_give, LOCK_START

    integer, parameter :: DW = c_int32_t, HND = c_intptr_t
    integer(c_size_t), parameter :: STACK = 8388608
    integer(DW), parameter :: RESERVE_STACK = int(z'10000', DW), FOREVER = -1
    integer(c_int64_t), parameter :: LOCK_START(16) = 0
    integer(c_intptr_t), target, save :: claim = 0       ! SRWLOCK

    abstract interface
        function question() bind(C) result(answer)
            import :: c_int
            integer(c_int) :: answer
        end function question
    end interface

    interface
        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error

        function w_create_thread(security, stack, work, argument, flags, number) &
                bind(C, name='CreateThread') result(h)
            import :: c_ptr, c_funptr, c_size_t, DW, HND
            type(c_ptr), value :: security, argument, number
            integer(c_size_t), value :: stack
            type(c_funptr), value :: work
            integer(DW), value :: flags
            integer(HND) :: h
        end function w_create_thread

        function w_wait(h, limit) bind(C, name='WaitForSingleObject') result(outcome)
            import :: DW, HND
            integer(HND), value :: h
            integer(DW), value :: limit
            integer(DW) :: outcome
        end function w_wait

        function w_close(h) bind(C, name='CloseHandle') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_close

        subroutine w_lock(lock) bind(C, name='AcquireSRWLockExclusive')
            import :: c_ptr
            type(c_ptr), value :: lock
        end subroutine w_lock

        function w_try_lock(lock) bind(C, name='TryAcquireSRWLockExclusive') result(ok)
            import :: c_ptr, c_signed_char
            type(c_ptr), value :: lock
            integer(c_signed_char) :: ok        ! BOOLEAN, one byte
        end function w_try_lock

        subroutine w_unlock(lock) bind(C, name='ReleaseSRWLockExclusive')
            import :: c_ptr
            type(c_ptr), value :: lock
        end subroutine w_unlock

        function w_library(name) bind(C, name='GetModuleHandleA') result(h)
            import :: c_char, HND
            character(kind=c_char), intent(in) :: name(*)
            integer(HND) :: h
        end function w_library

        function w_address(library, name) bind(C, name='GetProcAddress') result(address)
            import :: c_char, HND, c_funptr
            integer(HND), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function w_address
    end interface

contains

    integer(c_int) function host_thread_start(work, argument, thread) result(e)
        type(c_funptr), intent(in) :: work
        type(c_ptr), intent(in) :: argument
        integer(int64), intent(out) :: thread
        integer(HND) :: h
        thread = NO_HANDLE
        h = w_create_thread(c_null_ptr, STACK, work, argument, RESERVE_STACK, c_null_ptr)
        e = 0
        if (h == 0) then
            e = w_last_error()
        else
            thread = h
        end if
    end function host_thread_start

    subroutine host_thread_join(thread)
        integer(int64), intent(in) :: thread
        integer(c_int) :: ignored
        ignored = w_wait(int(thread, HND), FOREVER)
        ignored = w_close(int(thread, HND))
    end subroutine host_thread_join

    subroutine host_lock_take(lock)
        integer(c_int64_t), intent(inout), target :: lock(16)
        call w_lock(c_loc(lock))
    end subroutine host_lock_take

    subroutine host_lock_give(lock)
        integer(c_int64_t), intent(inout), target :: lock(16)
        call w_unlock(c_loc(lock))
    end subroutine host_lock_give

    logical function host_claim()
        !! Whether nobody holds the claim. It then belongs to the caller.
        host_claim = w_try_lock(c_loc(claim)) /= 0
    end function host_claim

    subroutine host_unclaim()
        call w_unlock(c_loc(claim))
    end subroutine host_unclaim

    logical function host_in_openmp()
        !! Asks the OpenMP library of the program, which fortstd does not link.
        procedure(question), pointer :: in_parallel
        type(c_funptr) :: address
        integer(HND) :: library
        host_in_openmp = .false.
        library = w_library('libgomp-1.dll' // c_null_char)
        if (library == 0) return
        address = w_address(library, 'omp_in_parallel' // c_null_char)
        if (.not. c_associated(address)) return
        call c_f_procpointer(address, in_parallel)
        host_in_openmp = in_parallel() /= 0
    end function host_in_openmp

#endif
#endif
end module fortstd_threads_windows
