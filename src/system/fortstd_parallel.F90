module fortstd_parallel
    !! A loop whose items several threads work on at the same time.
    !!
    !! `threads = parallel_threads(n, least)`
    !! `call parallel_do(step, n, threads, context)`
    use iso_c_binding, only: c_int, c_ptr, c_null_ptr, c_loc, c_funloc, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_system, only: system_can, system_cores, CAN_USE_THREADS
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_threads_posix
    use fortstd_threads_windows
    use fortstd_threads_none
    implicit none
    private

    public :: parallel_do, parallel_threads, parallel_step

    abstract interface
        subroutine parallel_step(item, thread, context)
            !! Item `item` of 1 to n, in thread `thread` of 1 to `threads`,
            !! which tells its own work space from that of the others.
            import :: int64, c_ptr
            integer(int64), intent(in) :: item
            integer, intent(in) :: thread
            type(c_ptr), intent(in) :: context
        end subroutine parallel_step
    end interface

    type :: member_t
        procedure(parallel_step), pointer, nopass :: step => null()
        integer(int64) :: n = 0
        integer :: thread = 0, threads = 1
        type(c_ptr) :: context = c_null_ptr
    end type member_t

    integer, volatile, save :: cores = 0        ! asked once, since the answer comes from files

contains

    integer function parallel_threads(n, least) result(threads)
        !! How many threads `n` items are worth if each shall get `least` of
        !! them or more: at most the cores this program may use or
        !! OMP_NUM_THREADS, and one where the caller is parallel already.
        integer(int64), intent(in) :: n, least
        character(len=20) :: value
        integer :: wanted, status
        threads = 1
        if (n / max(1_int64, least) < 2) return
        if (.not. system_can(CAN_USE_THREADS)) return
        if (host_in_openmp()) return
        if (cores == 0) cores = system_cores()
        threads = cores
        call get_environment_variable('OMP_NUM_THREADS', value, status=status)
        if (status == 0) then
            read (value, *, iostat=status) wanted       ! the first of a list
            if (status == 0 .and. wanted > 0) threads = min(threads, wanted)
        end if
        threads = int(min(int(threads, int64), n / max(1_int64, least)))
    end function parallel_threads

    recursive subroutine parallel_do(step, n, threads, context)
        !! Calls `step` for 1 to `n`. Thread t takes the items t, t + threads
        !! and so on, the caller those of thread 1. A loop started while
        !! another one runs, also from inside it, stays in its caller. Items
        !! must not depend on each other. `step` is a module procedure.
        procedure(parallel_step) :: step
        integer(int64), intent(in) :: n
        integer, intent(in) :: threads
        type(c_ptr), intent(in) :: context
        type(member_t), allocatable, target :: member(:)
        integer(int64), allocatable :: started(:)
        integer(int64) :: item
        integer :: k, used
        used = int(max(1_int64, min(int(threads, int64), n)))
        if (used > 1) then
            if (.not. host_claim()) used = 1
        end if
        if (used == 1) then
            do item = 1, n
                call step(item, 1, context)
            end do
            return
        end if
        allocate (member(used), started(used))
        do k = 1, used
            member(k)%step => step
            member(k)%n = n
            member(k)%thread = k
            member(k)%threads = used
            member(k)%context = context
        end do
        do k = 2, used
            if (host_thread_start(c_funloc(run_member), c_loc(member(k)), started(k)) /= 0) started(k) = NO_HANDLE
        end do
        call run(member(1))
        do k = 2, used
            if (started(k) == NO_HANDLE) then
                call run(member(k))         ! the system gave no thread for it
            else
                call host_thread_join(started(k))
            end if
        end do
        call host_unclaim()
    end subroutine parallel_do

    recursive function run_member(argument) bind(C) result(nothing)
        type(c_ptr), value :: argument
        type(c_ptr) :: nothing
        type(member_t), pointer :: member
        call c_f_pointer(argument, member)
        call run(member)
        nothing = c_null_ptr
    end function run_member

    recursive subroutine run(member)
        type(member_t), intent(in) :: member
        integer(int64) :: item
        do item = member%thread, member%n, member%threads
            call member%step(item, member%thread, member%context)
        end do
    end subroutine run

end module fortstd_parallel
