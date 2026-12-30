module fortstd_ready_types
    !! Types shared by the interface for many connections and its version for
    !! each operating system.
    use iso_c_binding, only: c_ptr, c_null_ptr
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    type, public :: ready_t
        !! Copies stand for the same set. Only one thread adds, changes,
        !! removes and waits, all may wake it.
        integer(int64) :: handle = NO_HANDLE
        integer(int64) :: bell = NO_HANDLE      ! where the system needs one to wake
        logical :: is_packed = .false.          ! how Linux lays out its events here
        type(c_ptr) :: sources = c_null_ptr     ! where the system does not keep them
    end type ready_t

    type, public :: ready_event_t
        integer(int64) :: tag = 0
        logical :: can_read = .false., can_write = .false.
        logical :: has_ended = .false.          ! in both directions, or by an error
    end type ready_event_t

end module fortstd_ready_types
