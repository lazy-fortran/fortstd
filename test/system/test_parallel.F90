module loops
    !! The loops of the test, since the steps have to be module procedures.
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_parallel, only: parallel_do, parallel_threads, lock_t, lock_take, lock_give
    use fortstd_system, only: time_steady, time_sleep
    use fortstd_string, only: string_list_t
    use fortstd_json_parse, only: json_extract_int, json_extract_string
    implicit none

    type :: table_t
        integer :: calls(1000) = 0, thread(1000) = 0
        integer(int64) :: first(8) = huge(1_int64), last(8) = 0     ! times of each thread
        integer(int64) :: work(8) = 0
        type(table_t), pointer :: inner => null()
    end type table_t

    type :: shared_t
        type(lock_t) :: lock
        integer :: count = 0
        logical :: go = .false., seen = .false.
    end type shared_t

contains

    subroutine answer(context)
        !! Waits for the starter, which only another thread can do.
        type(c_ptr), intent(in) :: context
        type(shared_t), pointer :: shared
        integer(int64) :: deadline
        call c_f_pointer(context, shared)
        deadline = time_steady() + 5000000000_int64
        do while (.not. shared%seen .and. time_steady() < deadline)
            call lock_take(shared%lock)
            shared%seen = shared%go
            call lock_give(shared%lock)
            call time_sleep(1000000_int64)
        end do
        call time_sleep(100000000_int64)
        shared%count = 7
    end subroutine answer

    subroutine count_up(item, thread, context)
        !! Reads and writes far enough apart for others to come in between.
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(shared_t), pointer :: shared
        integer :: before
        call c_f_pointer(context, shared)
        call lock_take(shared%lock)
        before = shared%count
        call time_sleep(100000_int64)
        shared%count = before + 1
        call lock_give(shared%lock)
    end subroutine count_up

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

    recursive subroutine keep_texts(item, thread, context)
        !! A list that grows and is sorted, and a value deep in a JSON text. Counts what is right.
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(table_t), pointer :: table
        type(string_list_t) :: list
        integer :: k, value
        logical :: found
        call c_f_pointer(context, table)
        do k = 100, 1, -1
            call list%push(repeat(achar(96 + mod(int(item), 26) + 1), k))
        end do
        call list%sort()
        do k = 1, 100
            if (len(list%items(k)%s) /= k) return
            if (verify(list%items(k)%s, achar(96 + mod(int(item), 26) + 1)) > 0) return
        end do
        call json_extract_int('{"' // list%items(20)%s // '": {"b": [1, ' // achar(48 + mod(int(item), 10)) // ']}}', &
            list%items(20)%s // '.b[2]', value, found)
        if (found .and. value == mod(item, 10_int64)) table%calls(item) = 1
    end subroutine keep_texts

    recursive subroutine decode_signs(item, thread, context)
        !! Signs of one to four bytes, each thread with others. Counts what is right.
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        character(len=*), parameter :: ESCAPED(0:3) = [character(len=12) :: '\u0041', '\u00e9', '\u20ac', '\ud83d\ude42']
        character(len=*), parameter :: SIGNS(0:3) = [character(len=4) :: 'A', achar(195) // achar(169), &
            achar(226) // achar(130) // achar(172), achar(240) // achar(159) // achar(153) // achar(130)]
        type(table_t), pointer :: table
        character(len=:), allocatable :: value
        integer :: kind
        logical :: found
        call c_f_pointer(context, table)
        kind = int(mod(item, 4_int64))
        call json_extract_string('{"a": "' // repeat(trim(ESCAPED(kind)), 1000) // '"}', 'a', value, found)
        if (.not. found) return
        if (value == repeat(trim(SIGNS(kind)), 1000)) table%calls(item) = 1
    end subroutine decode_signs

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

    subroutine rest_beside(context)
        !! A loop in a thread of its own.
        type(c_ptr), intent(in) :: context
        call parallel_do(rest, 8_int64, 4, context)
    end subroutine rest_beside

    subroutine one_is_long(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        if (item == 1) call time_sleep(300000000_int64)
        call note(item, thread, context)
    end subroutine one_is_long

    subroutine ask_for_threads(item, thread, context)
        !! How many threads each item would be advised to use.
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(table_t), pointer :: table
        call c_f_pointer(context, table)
        call time_sleep(20000000_int64)
        table%calls(item) = parallel_threads(1000000_int64, 1_int64)
        table%thread(item) = thread
        call time_sleep(20000000_int64)
    end subroutine ask_for_threads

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
    use fortstd_parallel, only: parallel_do, parallel_threads, background_t, background_start, &
        background_done, background_wait, lock_take, lock_give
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
    type(shared_t), target :: shared
    type(background_t) :: background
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
    call test_assert(suite, all(inner%calls == 1) .and. maxval(inner%thread) == threads, &
        'a loop in a parallel loop has its threads')

    table = table_t()
    inner = table_t()
    call background_start(background, rest_beside, c_loc(inner))
    call parallel_do(rest, 8_int64, 4, c_loc(table))
    call background_wait(background)
    call test_assert(suite, all(table%calls(:8) == 1) .and. all(inner%calls(:8) == 1), 'every item of two loops once')
    if (threads > 1) call test_assert(suite, max(maxval(table%first(:4)), maxval(inner%first(:4))) &
        < min(minval(table%last(:4)), minval(inner%last(:4))), 'two loops at the same time have all their threads')

    table = table_t()
    call parallel_do(one_is_long, 100_int64, 2, c_loc(table), uneven=.true.)
    call test_assert(suite, all(table%calls(:100) == 1) .and. all(table%calls(101:) == 0), 'every item by turns once')
    call test_assert_equal_int(suite, merge(1, 100, threads > 1), count(table%thread(:100) == table%thread(1)), &
        'nobody waits behind a long item')

    table = table_t()
    call parallel_do(note, MANY, 4, c_loc(table))
    call test_assert_equal_int(suite, threads, maxval(table%thread), 'threads again after a nested loop')

    table = table_t()
    call parallel_do(keep_texts, MANY, 8, c_loc(table))
    call test_assert_equal_int(suite, int(MANY), sum(table%calls), 'each thread has its own texts')

    table = table_t()
    call parallel_do(decode_signs, MANY, 7, c_loc(table))
    call test_assert_equal_int(suite, int(MANY), sum(table%calls), 'each thread decodes its own signs')

    call parallel_do(count_up, 200_int64, 4, c_loc(shared))
    call test_assert_equal_int(suite, 200, shared%count, 'nobody comes between under a lock')

    call test_assert(suite, background_done(background), 'done without any work')
    if (threads > 1) then
        call background_start(background, answer, c_loc(shared))
        call test_assert(suite, .not. background_done(background), 'the starter goes on')
        call lock_take(shared%lock)
        shared%go = .true.
        call lock_give(shared%lock)
        do while (.not. background_done(background))
            call time_sleep(1000000_int64)
        end do
        call test_assert(suite, shared%seen .and. shared%count == 7, 'done after the last statement')
        call background_wait(background)
        shared%count = 0
        call background_start(background, answer, c_loc(shared))
    else
        shared%go = .true.
        call background_start(background, answer, c_loc(shared))
    end if
    call background_wait(background)
    call test_assert_equal_int(suite, 7, shared%count, 'waited for the work')
    shared%count = 0
    call background_start(background, answer, c_loc(shared), st)
    call background_wait(background)
    call test_assert(suite, st%ok() .eqv. threads > 1, 'a caller can ask whether it has a thread')
    call test_assert_equal_int(suite, merge(7, 0, st%ok()), shared%count, 'nothing done without one')

    call system_set_variable('OMP_NUM_THREADS', status=st)
    call test_assert_equal_int(suite, merge(system_cores(), 1, system_can(CAN_USE_THREADS)), &
        parallel_threads(1000000_int64, 1_int64), 'all cores for much work')
    call test_assert_equal_int(suite, 1, parallel_threads(199_int64, 100_int64), 'one thread for little work')
    table = table_t()
    k = min(system_cores(), 1000)
    call parallel_do(ask_for_threads, int(k, int64), k, c_loc(table))
    call test_assert(suite, all(table%calls(:k) == 1), 'no more threads where all cores have work')
    table = table_t()
    call parallel_do(ask_for_threads, int(k, int64), k, c_loc(table), waiting=.true.)
    call test_assert(suite, all(table%calls(:k) == merge(system_cores(), 1, system_can(CAN_USE_THREADS))), &
        'all cores while others only wait')
    table = table_t()
    call parallel_do(ask_for_threads, 1_int64, 1, c_loc(table))
    call test_assert_equal_int(suite, merge(system_cores(), 1, system_can(CAN_USE_THREADS)), table%calls(1), &
        'all cores again after a loop')
    call test_assert_equal_int(suite, merge(min(3, system_cores()), 1, system_can(CAN_USE_THREADS)), &
        parallel_threads(399_int64, 100_int64), 'as many threads as have enough work')
    call system_set_variable('OMP_NUM_THREADS', '2,1', st)
    call test_assert(suite, parallel_threads(1000000_int64, 1_int64) <= 2, 'OMP_NUM_THREADS')
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_parallel
