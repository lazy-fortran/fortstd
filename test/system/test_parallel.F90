module loops
    !! The loops of the test, since the steps have to be module procedures.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_parallel, only: parallel_do
    use fortstd_system, only: time_steady, time_sleep
    implicit none

    type :: table_t
        integer :: calls(1000) = 0, thread(1000) = 0
        integer(int64) :: first(8) = huge(1_int64), last(8) = 0     ! times of each thread
        integer(int64) :: work(8) = 0
        type(table_t), pointer :: inner => null()
    end type table_t

contains

    subroutine note(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(table_t), pointer :: table
        call c_f_pointer(context, table)
        table%calls(item) = table%calls(item) + 1
        table%thread(item) = thread
        table%work(thread) = table%work(thread) + item
    end subroutine note

    subroutine rest(item, thread, context)
        !! Long enough for all threads to overlap, on one core too.
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(table_t), pointer :: table
        call c_f_pointer(context, table)
        table%first(thread) = min(table%first(thread), time_steady())
        call time_sleep(100000000_int64)
        table%last(thread) = time_steady()
        table%calls(item) = table%calls(item) + 1
    end subroutine rest

    subroutine nested(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(table_t), pointer :: table
        call c_f_pointer(context, table)
        if (item == 1) call parallel_do(note, 1000_int64, 4, c_loc(table%inner))
        call note(item, thread, context)
    end subroutine nested

end module loops

program test_parallel
    !! Every item once, in the thread that the partition says, at the same time
    !! as those of the others.
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int64
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortstd_status, only: status_t
    use fortstd_system, only: system_can, system_cores, system_set_variable, CAN_USE_THREADS
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_int
    use loops
    implicit none

    integer(int64), parameter :: MANY = 1000
    type(test_suite_t) :: suite
    type(status_t) :: st
    type(table_t), target :: table, inner
    integer :: k, threads

    call test_suite_init(suite, 'fortstd_parallel')
    threads = merge(4, 1, system_can(CAN_USE_THREADS))

    call parallel_do(note, MANY, 4, c_loc(table))
    call test_assert(suite, all(table%calls == 1), 'every item once')
    call test_assert(suite, all(table%thread == [(1 + modulo(k - 1, threads), k = 1, int(MANY))]), &
        'items of the threads by turns')
    call test_assert(suite, sum(table%work) == MANY * (MANY + 1) / 2, 'work space of each thread')

    table = table_t()
    call parallel_do(rest, 8_int64, 4, c_loc(table))
    call test_assert(suite, all(table%calls(:8) == 1), 'every slow item once')
    if (threads > 1) call test_assert(suite, maxval(table%first(:threads)) < minval(table%last(:threads)), &
        'all threads work at the same time')

    table = table_t()
    call parallel_do(note, 3_int64, 8, c_loc(table))
    call test_assert(suite, all(table%calls(:3) == 1) .and. all(table%calls(4:) == 0), 'fewer items than threads')
    call parallel_do(note, 0_int64, 8, c_loc(table))
    call test_assert_equal_int(suite, 3, sum(table%calls), 'no items')

    table = table_t()
    table%inner => inner
    call parallel_do(nested, 1_int64, 4, c_loc(table))
    call test_assert(suite, all(inner%calls == 1) .and. any(inner%thread /= 1) .eqv. threads > 1, &
        'a loop in a loop without threads')
    inner = table_t()
    call parallel_do(nested, 4_int64, 4, c_loc(table))
    call test_assert(suite, all(inner%calls == 1) .and. all(inner%thread == 1), &
        'a loop in a parallel loop stays in its thread')

    table = table_t()
    call parallel_do(note, MANY, 4, c_loc(table))
    call test_assert_equal_int(suite, threads, maxval(table%thread), 'threads again after a nested loop')

    call system_set_variable('OMP_NUM_THREADS', status=st)
    call test_assert_equal_int(suite, merge(system_cores(), 1, system_can(CAN_USE_THREADS)), &
        parallel_threads(1000000_int64, 1_int64), 'all cores for much work')
    call test_assert_equal_int(suite, 1, parallel_threads(199_int64, 100_int64), 'one thread for little work')
    call test_assert_equal_int(suite, merge(min(3, system_cores()), 1, system_can(CAN_USE_THREADS)), &
        parallel_threads(399_int64, 100_int64), 'as many threads as have enough work')
    call system_set_variable('OMP_NUM_THREADS', '2,1', st)
    call test_assert(suite, parallel_threads(1000000_int64, 1_int64) <= 2, 'OMP_NUM_THREADS')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_parallel
