module ringing
    !! Work of other threads, which has to be in module procedures.
    use iso_c_binding, only: c_ptr, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_parallel
    use fortstd_ready, only: ready_t, ready_wake
    use fortstd_system, only: time_sleep
    implicit none

    type :: ball_t
        type(lock_t) :: lock
        type(bell_t) :: bell
        integer :: turn = 0, count = 0
        type(ready_t) :: ready
    end type ball_t

contains

    recursive subroutine play(context)
        type(c_ptr), intent(in) :: context
        type(ball_t), pointer :: ball
        call c_f_pointer(context, ball)
        call hit(ball, 1)
    end subroutine play

    recursive subroutine hit(ball, side)
        !! 1000 times, each time after the other side.
        type(ball_t), intent(inout) :: ball
        integer, intent(in) :: side
        integer :: k
        do k = 1, 1000
            call lock_take(ball%lock)
            do while (ball%turn /= side)
                call bell_wait(ball%bell, ball%lock)
            end do
            ball%count = ball%count + 1
            ball%turn = 1 - side
            call bell_ring(ball%bell)
            call lock_give(ball%lock)
        end do
    end subroutine hit

    recursive subroutine wake_later(context)
        type(c_ptr), intent(in) :: context
        type(ball_t), pointer :: ball
        call c_f_pointer(context, ball)
        call time_sleep(100000000_int64)
        call ready_wake(ball%ready)
    end subroutine wake_later

end module ringing

module ready_cases
    !! Both ends of every connection are in this program.
    use iso_c_binding, only: c_loc, c_int
    use iso_fortran_env, only: int64
    use fortstd_lookup
    use fortstd_network
    use fortstd_parallel
    use fortstd_ready
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system, only: system_can, time_steady, CAN_USE_NETWORK
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, test_assert
    use ringing
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
#ifdef FORTSTD_LINUX
    interface
        integer(c_int) function get_limit(kind, limits) bind(C, name='getrlimit')
            import :: c_int, int64
            integer(c_int), value :: kind
            integer(int64), intent(out) :: limits(2)
        end function get_limit
        integer(c_int) function set_limit(kind, limits) bind(C, name='setrlimit')
            import :: c_int, int64
            integer(c_int), value :: kind
            integer(int64), intent(in) :: limits(2)
        end function set_limit
        integer(c_int) function duplicate(handle) bind(C, name='dup')
            import :: c_int
            integer(c_int), value :: handle
        end function duplicate
        integer(c_int) function close_handle(handle) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: handle
        end function close_handle
    end interface
#endif
    type(test_suite_t) :: suite
    type(status_t) :: status

contains

    subroutine good(what)
        character(*), intent(in) :: what
        if (status%ok()) then
            call test_assert(suite, .true., what)
        else
            call test_assert(suite, .false., what, status%message)
        end if
    end subroutine good

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine bells()
        type(ball_t), pointer :: ball
        type(background_t) :: other
        integer(int64) :: start, passed
        allocate (ball)
        call background_start(other, play, c_loc(ball), status)
        call good('a thread for the other player')
        call hit(ball, 0)
        call background_wait(other)
        call check(ball%count == 2000 .and. ball%turn == 0, 'two threads take turns')
        start = time_steady()
        call lock_take(ball%lock)
        call bell_wait(ball%bell, ball%lock, SECOND / 5)
        call lock_give(ball%lock)
        passed = time_steady() - start
        call check(passed >= SECOND / 5 .and. passed < 3 * SECOND, 'waiting for a bell ends at its limit')
        deallocate (ball)
    end subroutine bells

    subroutine open_pair(listener, here, there)
        type(listener_t), intent(in) :: listener
        type(connection_t), intent(out) :: here, there
        call network_connect(here, '127.0.0.1', listener%port, status, 5 * SECOND)
        if (status%ok()) call network_accept(there, listener, status, 5 * SECOND)
        if (.not. status%ok()) call good('a connection to test with')
    end subroutine open_pair

    subroutine one_connection()
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(ready_t) :: ready
        type(ready_event_t) :: events(8)
        character(len=8) :: buffer
        integer(int64) :: got, start, passed
        logical :: finished
        integer :: n
        call network_listen(listener, 0, status)
        call open_pair(listener, here, there)
        call ready_open(ready, status)
        call good('open a set')
        call ready_add(ready, there, 77_int64, status, reads=.true., writes=.false.)
        call good('add a connection')
        start = time_steady()
        call ready_wait(ready, events, n, status, SECOND / 10)
        passed = time_steady() - start
        call check(status%ok() .and. n == 0 .and. passed >= SECOND / 10 .and. passed < 3 * SECOND, &
            'nothing to read until the limit')
        call network_send(here, 'eleven byte', status)
        call wait_read(77_int64, 'data make it ready')
        call network_receive_now(there, buffer, got, finished, status)
        call check(status%ok() .and. got == 8 .and. buffer == 'eleven b' .and. .not. finished, 'the first part')
        call wait_read(77_int64, 'the rest is told again')
        call network_receive_now(there, buffer, got, finished, status)
        call check(got == 3 .and. buffer(:3) == 'yte', 'the second part')
        call network_receive_now(there, buffer, got, finished, status)
        call check(status%ok() .and. got == 0 .and. .not. finished, 'nothing more is no error and no end')
        call ready_change(ready, there, 78_int64, status, reads=.false., writes=.true.)
        call ready_wait(ready, events, n, status, 5 * SECOND)
        call check(n == 1 .and. events(1)%tag == 78 .and. events(1)%can_write .and. .not. events(1)%can_read, &
            'it can be written, under its new tag')
        call ready_change(ready, there, 78_int64, status, reads=.false., writes=.false.)
        call network_send(here, 'more', status)
        call ready_wait(ready, events, n, status, SECOND / 10)
        call check(n == 0, 'a resting connection is not told')
        call ready_change(ready, there, 79_int64, status, reads=.true., writes=.false.)
        call wait_read(79_int64, 'what came meanwhile is told')
        call network_receive_now(there, buffer, got, finished, status)
        call network_finish(here, status)
        call wait_read(79_int64, 'the end of the other side')
        call network_receive_now(there, buffer, got, finished, status)
        call check(status%ok() .and. finished .and. got == 0, 'is told as such')
        call ready_remove(ready, there)
        call ready_wait(ready, events, n, status, SECOND / 10)
        call check(n == 0, 'a removed connection is silent')
        call ready_add(ready, there, 80_int64, status, reads=.true., writes=.false.)
        call good('it can be added again')
        call wait_read(80_int64, 'and is told again')
        call ready_remove(ready, there)
        call ready_add(ready, listener, 5_int64, status)
        call network_close(there, status)
        call network_close(here, status)
        call network_connect(here, '127.0.0.1', listener%port, status, 5 * SECOND)
        call wait_read(5_int64, 'somebody connects')
        call network_close(here, status)
        call ready_close(ready)
        call network_close(listener, status)

    contains

        subroutine wait_read(tag, what)
            integer(int64), intent(in) :: tag
            character(*), intent(in) :: what
            call ready_wait(ready, events, n, status, 5 * SECOND)
            call good(what)
            call check(n == 1 .and. events(1)%tag == tag .and. events(1)%can_read, what)
        end subroutine wait_read
    end subroutine one_connection

    subroutine full_connection()
        !! 50 million bytes in order, never more than the system takes.
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(ready_t) :: ready
        type(ready_event_t) :: events(8)
        character(len=:), allocatable :: sent_text, got_text
        character(len=:), allocatable :: got_text_part
        integer(int64) :: sent, got, n_sent, n_got, size_all
        logical :: finished, was_full
        integer :: n, k
        size_all = 50000000
        allocate (character(len=size_all) :: sent_text, got_text)
        do k = 1, int(size_all)
            sent_text(k:k) = achar(modulo(k * 7 + k / 251, 128))
        end do
        call network_listen(listener, 0, status)
        call open_pair(listener, here, there)
        call ready_open(ready, status)
        call ready_add(ready, here, 1_int64, status, reads=.false., writes=.true.)
        n_sent = 0
        n_got = 0
        was_full = .false.
        do while (n_sent < size_all)
            call network_send_now(here, sent_text(n_sent + 1:), sent, status)
            if (.not. status%ok()) exit
            n_sent = n_sent + sent
            if (sent > 0) cycle
            if (.not. was_full) then
                call ready_wait(ready, events, n, status, SECOND / 20)
                call check(n == 0, 'a full connection cannot be written')
                call ready_add(ready, there, 2_int64, status, reads=.true., writes=.false.)
                was_full = .true.
            end if
            call ready_wait(ready, events, n, status, 5 * SECOND)
            do k = 1, n
                if (events(k)%tag == 2) call receive()
            end do
        end do
        call good('send all')
        call check(was_full, 'the connection was full once')
        call network_finish(here, status)
        do
            call network_receive(there, got_text_part, status, 5 * SECOND)
            if (.not. status%ok() .or. len(got_text_part) == 0) exit
            got_text(n_got + 1:n_got + len(got_text_part)) = got_text_part
            n_got = n_got + len(got_text_part)
        end do
        call check(n_got == size_all, 'every byte arrives')
        call check(got_text == sent_text, 'in order')
        call ready_close(ready)
        call network_close(here, status)
        call network_close(there, status)
        call network_close(listener, status)

    contains

        subroutine receive()
            call network_receive_now(there, got_text(n_got + 1:min(size_all, n_got + 100000)), got, finished, status)
            n_got = n_got + got
        end subroutine receive
    end subroutine full_connection

    subroutine which_of_many(n_pairs)
        !! Those that got something, and only those, however many there are.
        integer, intent(in) :: n_pairs
        type(listener_t) :: listener
        type(connection_t), allocatable :: here(:), there(:)
        type(ready_t) :: ready
        type(ready_event_t) :: events(64)
        logical, allocatable :: expected(:), found(:)
        character(len=16) :: buffer
        integer(int64) :: got, tag
        logical :: finished, right
        integer :: k, n, round
        call network_allow(int(2 * n_pairs + 100, int64), status)
        call good('more connections than a program has at first')
        allocate (here(n_pairs), there(n_pairs), expected(n_pairs), found(n_pairs))
        call network_listen(listener, 0, status)
        call ready_open(ready, status)
        do k = 1, n_pairs
            call open_pair(listener, here(k), there(k))
            call ready_add(ready, there(k), 2_int64**40 * k + k, status, reads=.true., writes=.false.)
        end do
        right = .true.
        do round = 1, 5
            do k = 1, n_pairs
                expected(k) = modulo(k * (round + 2), 7) < round
                if (expected(k)) call network_send(here(k), 'x', status)
            end do
            found = .false.
            do while (count(found) < count(expected))
                call ready_wait(ready, events, n, status, 5 * SECOND)
                if (n == 0) exit
                do k = 1, n
                    tag = events(k)%tag / 2_int64**40
                    right = right .and. events(k)%tag == 2_int64**40 * tag + tag
                    if (tag < 1 .or. tag > n_pairs) cycle
                    call network_receive_now(there(tag), buffer, got, finished, status)
                    found(tag) = found(tag) .or. got == 1
                end do
            end do
            right = right .and. all(found .eqv. expected)
        end do
        call check(right, 'exactly the connections with data are told')
        call ready_close(ready)
        do k = 1, n_pairs
            call network_close(here(k), status)
            call network_close(there(k), status)
        end do
        call network_close(listener, status)
    end subroutine which_of_many

    subroutine connects()
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(ready_t) :: ready
        character(len=:), allocatable :: address
        integer :: port
        call network_listen(listener, 0, status, address='')
        port = listener%port
        call ready_open(ready, status)
        call network_connect_begin(here, '127.0.0.1', port, status)
        call good('begin to connect')
        call outcome()
        call good('connected')
        call network_accept(there, listener, status, 5 * SECOND)
        call network_partner_address(there, address, status)
        call good('address of the other side')
        call check(address == '127.0.0.1', 'in its usual form, not ' // address)
        call ready_remove(ready, here)
        call network_close(here, status)
        call network_close(there, status)
        call network_close(listener, status)
        call network_connect_begin(here, '127.0.0.1', port, status)
        if (status%ok()) call outcome()
        call check(status%code == STD_ERR_NOT_FOUND, 'nobody listens any more')
        call network_close(here, status)
        call network_connect_begin(here, 'localhost', port, status)
        call check(status%code == STD_ERR_NOT_FOUND, 'a name is not searched here')
        call ready_close(ready)

    contains

        subroutine outcome()
            type(ready_event_t) :: events(4)
            integer :: n
            call ready_add(ready, here, 3_int64, status, reads=.false., writes=.true.)
            call ready_wait(ready, events, n, status, 5 * SECOND)
            call check(n == 1 .and. events(1)%can_write, 'the attempt has ended')
            call network_connect_end(here, status)
        end subroutine outcome
    end subroutine connects

    subroutine wakes()
        type(ball_t), pointer :: ball
        type(background_t) :: other
        type(ready_event_t) :: events(4)
        integer(int64) :: start, passed
        integer :: n
        allocate (ball)
        call ready_open(ball%ready, status)
        start = time_steady()
        call background_start(other, wake_later, c_loc(ball), status)
        call ready_wait(ball%ready, events, n, status, 10 * SECOND)
        passed = time_steady() - start
        call check(status%ok() .and. n == 0 .and. passed > SECOND / 20 .and. passed < 5 * SECOND, &
            'another thread wakes')
        call background_wait(other)
        call ready_wake(ball%ready)
        call ready_wake(ball%ready)
        start = time_steady()
        call ready_wait(ball%ready, events, n, status, 5 * SECOND)
        call check(time_steady() - start < SECOND, 'also before the wait')
        call ready_wait(ball%ready, events, n, status, SECOND / 10)
        call ready_wait(ball%ready, events, n, status, SECOND / 10)
        call check(time_steady() - start >= SECOND / 10, 'and not for ever')
        call ready_close(ball%ready)
        deallocate (ball)
    end subroutine wakes

    subroutine finds()
        type(string_list_t) :: list
        call network_addresses('localhost', list, status)
        call good('addresses of this computer')
        call check(is_loopback(list), 'in numbers')
        call network_addresses('192.0.2.7', list, status)
        call check(list%n == 1, 'one address')
        if (list%n == 1) call check(list%items(1)%s == '192.0.2.7', 'numbers stay')
        call network_addresses('2001:db8:0:0::7', list, status)
        if (list%n == 1) call check(list%items(1)%s == '2001:db8::7', 'in their short form')
        call network_addresses('a..b', list, status)
        call check(.not. status%ok() .and. list%n == 0, 'no address for an impossible name')
        call network_addresses('no-such-name.invalid', list, status)
        call check(any(status%code == [STD_ERR_NOT_FOUND, STD_ERR_BUSY]), 'no address for a name that nobody has')
#ifdef FORTSTD_LINUX
        call finds_without_files()
#endif
    end subroutine finds

#ifdef FORTSTD_LINUX
    subroutine finds_without_files()
        !! The name may well exist, so the answer must not be that it does not.
        integer(int64) :: before(2)
        type(string_list_t) :: list
        integer(c_int) :: handles(64), n, ignored
        ignored = get_limit(7_c_int, before)
        ignored = set_limit(7_c_int, [64_int64, before(2)])
        do n = 1, size(handles)
            handles(n) = duplicate(1_c_int)
            if (handles(n) < 0) exit
        end do
        call network_addresses('example.org', list, status)
        do n = n - 1, 1, -1
            ignored = close_handle(handles(n))
        end do
        ignored = set_limit(7_c_int, before)
        call check(status%code == STD_ERR_BUSY, 'nobody can be asked without a free file')
    end subroutine finds_without_files
#endif

    logical function is_loopback(list)
        type(string_list_t), intent(in) :: list
        integer :: k
        is_loopback = list%n > 0
        do k = 1, list%n
            if (list%items(k)%s /= '127.0.0.1' .and. list%items(k)%s /= '::1') is_loopback = .false.
        end do
    end function is_loopback

    subroutine finds_in_background()
        type(lookup_t) :: lookup
        type(lookup_answer_t) :: answer
        type(ready_t) :: ready
        type(ready_event_t) :: events(4)
        character(len=16) :: name
        integer(int64) :: start
        logical :: found, right, seen(200)
        integer :: k, n
        call ready_open(ready, status)
        call lookup_open(lookup, status, threads=8, ready=ready)
        call good('open a search')
        do k = 1, 200
            write (name, '("10.0.", i0, ".", i0)') k / 100, modulo(k, 100)
            call lookup_ask(lookup, trim(name), int(k, int64))
        end do
        seen = .false.
        right = .true.
        start = time_steady()
        do while (.not. all(seen) .and. time_steady() - start < 10 * SECOND)
            call lookup_next(lookup, answer, found)
            if (.not. found) then
                call ready_wait(ready, events, n, status, SECOND)
                cycle
            end if
            write (name, '("10.0.", i0, ".", i0)') answer%tag / 100, modulo(answer%tag, 100_int64)
            right = right .and. answer%status%ok() .and. answer%addresses%n == 1
            if (answer%addresses%n == 1) right = right .and. answer%addresses%items(1)%s == trim(name)
            seen(answer%tag) = .true.
        end do
        call check(all(seen) .and. right, 'every question has its answer')
        do k = 1, 100
            call lookup_ask(lookup, 'localhost', int(k, int64))
        end do
        start = time_steady()
        call lookup_close(lookup)
        call check(time_steady() - start < SECOND, 'closing does not wait')
        call ready_close(ready)
    end subroutine finds_in_background

end module ready_cases

program test_ready
    use ready_cases
    implicit none
    call test_suite_init(suite, 'ready')
    if (.not. system_can(CAN_USE_NETWORK)) stop
    call bells()
    call one_connection()
    call full_connection()
    call which_of_many(300)
    call connects()
    call wakes()
    call finds()
    call finds_in_background()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

end program test_ready
