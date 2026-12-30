module fortstd_parallel
    !! A loop whose items several threads work on at the same time, and work in
    !! the background.
    !!
    !! `threads = parallel_threads(n, least)`
    !! `call parallel_do(step, n, threads, context)`
    !!
    !! `call background_start(background, work, context)`
    !!
    !! gfortran keeps the length of a function result of the type
    !! `character(:), allocatable` in one place for all threads (GCC bug 113797).
    !! Work in threads gets such texts from subroutines.
    use iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_funloc, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_UNSUPPORTED
    use fortstd_system, only: system_can, system_cores, CAN_USE_THREADS
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_threads_posix
    use fortstd_threads_windows
    use fortstd_threads_none
    implicit none
    private

    public :: parallel_do, parallel_threads, parallel_step
    public :: background_start, background_done, background_wait, background_leave, background_work
    public :: lock_take, lock_give, bell_wait, bell_ring

    type, public :: lock_t
        !! What several threads change is touched only between `lock_take` and
        !! `lock_give`. A lock in use is never copied or moved.
        private
        integer(int64) :: words(16) = LOCK_START
    end type lock_t

    type, public :: bell_t
        !! Threads wait at it for something that a lock guards, until another
        !! one has changed it and rings. It is never copied or moved either.
        private
        integer(int64) :: words(16) = BELL_START
    end type bell_t

    abstract interface
        subroutine parallel_step(item, thread, context)
            !! Item `item` of 1 to n, in thread `thread` of 1 to `threads`,
            !! which tells its own work space from that of the others.
            import :: int64, c_ptr
            integer(int64), intent(in) :: item
            integer, intent(in) :: thread
            type(c_ptr), intent(in) :: context
        end subroutine parallel_step

        subroutine background_work(context)
            import :: c_ptr
            type(c_ptr), intent(in) :: context
        end subroutine background_work
    end interface

    type :: task_t
        procedure(background_work), pointer, nopass :: work => null()
        type(c_ptr) :: context = c_null_ptr
        integer(int64) :: thread = NO_HANDLE
        type(lock_t) :: lock
        logical :: done = .false., is_left = .false.
    end type task_t

    type, public :: background_t
        private
        type(task_t), pointer :: task => null()
    end type background_t

    type :: turn_t
        !! Of a loop whose threads take the next item when they have time.
        type(lock_t) :: lock
        integer(int64) :: next = 1
    end type turn_t

    type :: member_t
        procedure(parallel_step), pointer, nopass :: step => null()
        integer(int64) :: n = 0
        integer :: thread = 0, threads = 1
        type(c_ptr) :: context = c_null_ptr
        type(turn_t), pointer :: turn => null()
    end type member_t

    integer, volatile, save :: cores = 0        ! asked once, since the answer comes from files
    type(lock_t), save :: counting              ! of helpers
    integer, save :: helpers = 0                ! threads that work in loops beside their callers

contains

    integer function parallel_threads(n, least) result(threads)
        !! How many threads `n` items are worth if each shall get `least` of
        !! them or more: at most the cores this program may use or
        !! OMP_NUM_THREADS, without those at work in other loops. So it is one
        !! inside a loop that has all cores, or a parallel region of OpenMP.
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
        call lock_take(counting)
        threads = max(1, threads - helpers)
        call lock_give(counting)
        threads = int(min(int(threads, int64), n / max(1_int64, least)))
    end function parallel_threads

    recursive subroutine parallel_do(step, n, threads, context, uneven, waiting)
        !! Calls `step` for 1 to `n`. Thread t takes the items t, t + threads
        !! and so on, the caller those of thread 1. With `uneven=.true.`, for
        !! items that take different times, a thread takes the next one as soon
        !! as it is free. `waiting=.true.` says that the threads mostly wait,
        !! for example for a network, and leave the cores to others. Many loops may run at the same time, also one in
        !! another, and each has the threads that it wants. How many are good
        !! for work that needs a core says `parallel_threads`. Items must not
        !! depend on each other. `step` is a module procedure.
        procedure(parallel_step) :: step
        integer(int64), intent(in) :: n
        integer, intent(in) :: threads
        type(c_ptr), intent(in) :: context
        logical, intent(in), optional :: uneven, waiting
        type(member_t), allocatable, target :: member(:)
        type(turn_t), target :: turn
        integer(int64), allocatable :: started(:)
        integer(int64) :: item
        integer :: k, used, busy
        used = int(max(1_int64, min(int(threads, int64), n)))
        if (used > 1) then
            if (.not. system_can(CAN_USE_THREADS)) used = 1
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
            if (present(uneven)) then
                if (uneven) member(k)%turn => turn
            end if
        end do
        busy = used - 1
        if (present(waiting)) busy = merge(0, busy, waiting)
        call count_helpers(busy)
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
        call count_helpers(-busy)
    end subroutine parallel_do

    subroutine count_helpers(more)
        integer, intent(in) :: more
        call lock_take(counting)
        helpers = helpers + more
        call lock_give(counting)
    end subroutine count_helpers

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
        if (associated(member%turn)) then
            do
                call lock_take(member%turn%lock)
                item = member%turn%next
                member%turn%next = item + 1
                call lock_give(member%turn%lock)
                if (item > member%n) return
                call member%step(item, member%thread, member%context)
            end do
        end if
        do item = member%thread, member%n, member%threads
            call member%step(item, member%thread, member%context)
        end do
    end subroutine run

    ! work in the background

    subroutine background_start(background, work, context, status)
        !! Calls the module procedure `work` in a thread of its own and does not
        !! wait for it. Where the system gives no thread, it returns after the
        !! work, or with `status` without having done it, for work that only
        !! ends when the caller says so. A background that is still in use is
        !! waited for first.
        type(background_t), intent(inout) :: background
        procedure(background_work) :: work
        type(c_ptr), intent(in) :: context
        type(status_t), intent(out), optional :: status
        call background_wait(background)
        allocate (background%task)
        associate (task => background%task)
            task%work => work
            task%context = context
            if (host_thread_start(c_funloc(run_task), c_loc(background%task), task%thread) == 0) return
            task%thread = NO_HANDLE
            if (present(status)) then
                status = status_fail(STD_ERR_UNSUPPORTED, 'start in the background: the system gives no thread')
            else
                call work(context)
            end if
            task%done = .true.
        end associate
    end subroutine background_start

    logical function background_done(background)
        !! Whether the work has returned or none was started. What it wrote can
        !! be read then.
        type(background_t), intent(in) :: background
        background_done = .true.
        if (.not. associated(background%task)) return
        call lock_take(background%task%lock)
        background_done = background%task%done
        call lock_give(background%task%lock)
    end function background_done

    subroutine background_wait(background)
        !! Returns when the work has returned. Every background needs this once.
        type(background_t), intent(inout) :: background
        if (.not. associated(background%task)) return
        if (background%task%thread /= NO_HANDLE) call host_thread_join(background%task%thread)
        deallocate (background%task)
    end subroutine background_wait

    subroutine background_leave(background)
        !! Instead of `background_wait`: the work goes on and nobody asks for
        !! it any more. What it uses has to stay until the program ends or be
        !! freed by the work itself.
        type(background_t), intent(inout) :: background
        integer(int64) :: thread
        logical :: is_done
        if (.not. associated(background%task)) return
        thread = background%task%thread
        call lock_take(background%task%lock)
        is_done = background%task%done
        background%task%is_left = .not. is_done
        call lock_give(background%task%lock)
        if (is_done) then
            call background_wait(background)
        else
            call host_thread_leave(thread)
            background%task => null()
        end if
    end subroutine background_leave

    recursive function run_task(argument) bind(C) result(nothing)
        type(c_ptr), value :: argument
        type(c_ptr) :: nothing
        type(task_t), pointer :: task
        logical :: is_left
        call c_f_pointer(argument, task)
        call task%work(task%context)
        call lock_take(task%lock)
        task%done = .true.
        is_left = task%is_left
        call lock_give(task%lock)
        if (is_left) deallocate (task)
        nothing = c_null_ptr
    end function run_task

    subroutine lock_take(lock)
        !! Waits until no other thread has it. A thread takes it only once.
        type(lock_t), intent(inout) :: lock
        call host_lock_take(lock%words)
    end subroutine lock_take

    subroutine lock_give(lock)
        type(lock_t), intent(inout) :: lock
        call host_lock_give(lock%words)
    end subroutine lock_give

    subroutine bell_wait(bell, lock, limit)
        !! The caller has taken `lock` and has it again afterwards. Meanwhile
        !! others can take it. The wait may also end without a ring, or after
        !! `limit` nanoseconds, so look at what is awaited in a loop.
        type(bell_t), intent(inout) :: bell
        type(lock_t), intent(inout) :: lock
        integer(int64), intent(in), optional :: limit
        integer(int64) :: longest
        longest = -1
        if (present(limit)) longest = min(max(0_int64, limit), 2_int64**62)
        call host_bell_wait(bell%words, lock%words, longest)
    end subroutine bell_wait

    subroutine bell_ring(bell, for_all)
        !! One of the waiting threads goes on, or all of them.
        type(bell_t), intent(inout) :: bell
        logical, intent(in), optional :: for_all
        logical :: every
        every = .false.
        if (present(for_all)) every = for_all
        call host_bell_ring(bell%words, every)
    end subroutine bell_ring

end module fortstd_parallel
