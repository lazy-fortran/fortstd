module fortstd_threads_posix
#ifndef FORTSTD_WINDOWS
#ifdef FORTSTD_POSIX
#ifndef FORTSTD_WEB
#ifndef FORTSTD_SERIAL
    !! Threads of Linux and macOS.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: host_thread_start, host_thread_join, host_claim, host_unclaim, host_in_openmp
    public :: host_lock_take, host_lock_give, LOCK_START

    ! Both systems give fewer than 128 bytes to these records.
    integer, parameter :: RECORD = 16
    integer(c_size_t), parameter :: STACK = 8388608      ! macOS gives a new thread 512 KiB only
#ifdef FORTSTD_MACOS
    integer(c_int64_t), parameter :: LOCK_START(RECORD) = [850045863_c_int64_t, spread(0_c_int64_t, 1, RECORD - 1)]
    integer(c_intptr_t), parameter :: EVERY_LIBRARY = -2
#else
    integer(c_int64_t), parameter :: LOCK_START(RECORD) = 0
    integer(c_intptr_t), parameter :: EVERY_LIBRARY = 0
#endif
    integer(c_int64_t), target, save :: claim(RECORD) = LOCK_START

    abstract interface
        function question() bind(C) result(answer)
            import :: c_int
            integer(c_int) :: answer
        end function question
    end interface

    interface
        function c_attributes(record) bind(C, name='pthread_attr_init') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: record(*)
            integer(c_int) :: e
        end function c_attributes

        function c_free_attributes(record) bind(C, name='pthread_attr_destroy') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: record(*)
            integer(c_int) :: e
        end function c_free_attributes

        function c_stack(record, n) bind(C, name='pthread_attr_setstacksize') result(e)
            import :: c_int, c_int64_t, c_size_t
            integer(c_int64_t), intent(inout) :: record(*)
            integer(c_size_t), value :: n
            integer(c_int) :: e
        end function c_stack

        function c_create(thread, record, work, argument) bind(C, name='pthread_create') result(e)
            import :: c_int, c_int64_t, c_intptr_t, c_ptr, c_funptr
            integer(c_intptr_t), intent(out) :: thread
            integer(c_int64_t), intent(in) :: record(*)
            type(c_funptr), value :: work
            type(c_ptr), value :: argument
            integer(c_int) :: e
        end function c_create

        function c_join(thread, answer) bind(C, name='pthread_join') result(e)
            import :: c_int, c_intptr_t, c_ptr
            integer(c_intptr_t), value :: thread
            type(c_ptr), value :: answer
            integer(c_int) :: e
        end function c_join

        function c_lock(mutex) bind(C, name='pthread_mutex_lock') result(e)
            import :: c_int, c_ptr
            type(c_ptr), value :: mutex
            integer(c_int) :: e
        end function c_lock

        function c_trylock(mutex) bind(C, name='pthread_mutex_trylock') result(e)
            import :: c_int, c_ptr
            type(c_ptr), value :: mutex
            integer(c_int) :: e
        end function c_trylock

        function c_unlock(mutex) bind(C, name='pthread_mutex_unlock') result(e)
            import :: c_int, c_ptr
            type(c_ptr), value :: mutex
            integer(c_int) :: e
        end function c_unlock

        function c_dlsym(library, name) bind(C, name='dlsym') result(address)
            import :: c_char, c_ptr, c_funptr
            type(c_ptr), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function c_dlsym
    end interface

contains

    integer(c_int) function host_thread_start(work, argument, thread) result(e)
        type(c_funptr), intent(in) :: work
        type(c_ptr), intent(in) :: argument
        integer(int64), intent(out) :: thread
        integer(c_int64_t) :: record(RECORD)
        integer(c_intptr_t) :: started
        integer(c_int) :: ignored
        thread = NO_HANDLE
        e = c_attributes(record)
        if (e /= 0) return
        e = c_stack(record, STACK)
        if (e == 0) e = c_create(started, record, work, argument)
        ignored = c_free_attributes(record)
        if (e == 0) thread = started
    end function host_thread_start

    subroutine host_thread_join(thread)
        integer(int64), intent(in) :: thread
        integer(c_int) :: ignored
        ignored = c_join(int(thread, c_intptr_t), c_null_ptr)
    end subroutine host_thread_join

    subroutine host_lock_take(lock)
        integer(c_int64_t), intent(inout), target :: lock(RECORD)
        integer(c_int) :: ignored
        ignored = c_lock(c_loc(lock))
    end subroutine host_lock_take

    subroutine host_lock_give(lock)
        integer(c_int64_t), intent(inout), target :: lock(RECORD)
        integer(c_int) :: ignored
        ignored = c_unlock(c_loc(lock))
    end subroutine host_lock_give

    logical function host_claim()
        !! Whether nobody holds the claim. It then belongs to the caller.
        host_claim = c_trylock(c_loc(claim)) == 0
    end function host_claim

    subroutine host_unclaim()
        integer(c_int) :: ignored
        ignored = c_unlock(c_loc(claim))
    end subroutine host_unclaim

    logical function host_in_openmp()
        !! Asks the OpenMP library of the program, which fortstd does not link.
        procedure(question), pointer :: in_parallel
        type(c_funptr) :: address
        host_in_openmp = .false.
        address = c_dlsym(transfer(EVERY_LIBRARY, c_null_ptr), 'omp_in_parallel' // c_null_char)
        if (.not. c_associated(address)) return
        call c_f_procpointer(address, in_parallel)
        host_in_openmp = in_parallel() /= 0
    end function host_in_openmp

#endif
#endif
#endif
#endif
end module fortstd_threads_posix
