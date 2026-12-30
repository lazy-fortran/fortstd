module fortstd_threads_none
#ifdef FORTSTD_SERIAL
#define FORTSTD_NO_THREADS
#endif
#ifdef FORTSTD_WEB
#define FORTSTD_NO_THREADS
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#define FORTSTD_NO_THREADS
#endif
#endif
#ifdef FORTSTD_NO_THREADS
    !! A system without threads or a build with FORTSTD_SERIAL. The claim is never given, so that every loop
    !! runs in its caller.
    use iso_c_binding, only: c_int, c_ptr, c_funptr
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: host_thread_start, host_thread_join, host_claim, host_unclaim, host_in_openmp
    public :: host_lock_take, host_lock_give, LOCK_START
    public :: host_thread_leave, host_bell_wait, host_bell_ring, BELL_START

    integer(int64), parameter :: LOCK_START(16) = 0, BELL_START(16) = 0

contains

    integer(c_int) function host_thread_start(work, argument, thread) result(e)
        type(c_funptr), intent(in) :: work
        type(c_ptr), intent(in) :: argument
        integer(int64), intent(out) :: thread
        thread = NO_HANDLE
        e = 1
    end function host_thread_start

    subroutine host_thread_join(thread)
        integer(int64), intent(in) :: thread
    end subroutine host_thread_join

    subroutine host_lock_take(lock)
        integer(int64), intent(inout) :: lock(16)
    end subroutine host_lock_take

    subroutine host_lock_give(lock)
        integer(int64), intent(inout) :: lock(16)
    end subroutine host_lock_give

    subroutine host_thread_leave(thread)
        integer(int64), intent(in) :: thread
    end subroutine host_thread_leave

    subroutine host_bell_wait(bell, lock, limit)
        !! Nobody else could ring.
        integer(int64), intent(inout) :: bell(16), lock(16)
        integer(int64), intent(in) :: limit
    end subroutine host_bell_wait

    subroutine host_bell_ring(bell, for_all)
        integer(int64), intent(inout) :: bell(16)
        logical, intent(in) :: for_all
    end subroutine host_bell_ring

    logical function host_claim()
        host_claim = .false.
    end function host_claim

    subroutine host_unclaim()
    end subroutine host_unclaim

    logical function host_in_openmp()
        host_in_openmp = .false.
    end function host_in_openmp

#endif
end module fortstd_threads_none
