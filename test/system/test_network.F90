program test_network
    !! Both ends of every connection are in this program. The numbers of ports
    !! and addresses are read by the system itself, so an error in them shows.
    use iso_fortran_env, only: int64
    use fortstd_network
    use fortstd_program
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system, only: time_steady, time_sleep, program_own, system_can, system_name, folder_create_temporary, &
        folder_remove_tree, file_exists, file_info, file_write_all, file_info_t, CAN_USE_NETWORK, CAN_SET_PERMISSIONS
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    type(status_t) :: status
    type(test_suite_t) :: suite
    type(string_list_t) :: arguments
    character(len=:), allocatable :: folder

    call program_arguments(arguments)
    if (arguments%n > 0) then
        if (arguments%n > 1) call hold_name(arguments%items(2)%s)
        call time_sleep(20 * SECOND)        ! as the started program
        stop
    end if
    call test_suite_init(suite, 'network')
    if (.not. system_can(CAN_USE_NETWORK)) stop
    call talk('127.0.0.1', '127.0.0.1')
    call talk('localhost', '127.0.0.1')
    call talk('127.0.0.1', '')
    call limits()
    call failures()
    call large_text()
    call many_at_once('')
    call folder_create_temporary('fortstd-network-', folder, status)
    call many_at_once(folder // '/many')
    call local_names()
    call ends()
    call started_program()
    call datagrams('127.0.0.1')
    call datagrams('::1')
    call group()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine good(status, what)
        type(status_t), intent(in) :: status
        character(*), intent(in) :: what
        if (status%ok()) then
            call check(.true., what)
        else
            call test_assert(suite, .false., what, status%message)
        end if
    end subroutine good

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(*), intent(in) :: what
        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine check_equal(actual, expected, what)
        character(*), intent(in) :: actual, expected, what
        call test_assert_equal_str(suite, expected, actual, what)
    end subroutine check_equal

    subroutine open_pair(listener, here, there)
        type(listener_t), intent(out) :: listener
        type(connection_t), intent(out) :: here, there
        call network_listen(listener, 0, status)
        call good(status, 'listen')
        call network_connect(here, '127.0.0.1', listener%port, status, 5 * SECOND)
        call good(status, 'connect')
        call network_accept(there, listener, status, 5 * SECOND)
        call good(status, 'accept')
    end subroutine open_pair

    subroutine close_all(listener, here, there)
        type(listener_t), intent(inout) :: listener
        type(connection_t), intent(inout) :: here, there
        call network_close(here, status)
        call good(status, 'close one end')
        call network_close(there, status)
        call good(status, 'close the other end')
        call network_close(listener, status)
        call good(status, 'close the listener')
    end subroutine close_all

    subroutine talk(host, address)
        character(*), intent(in) :: host, address
        type(listener_t) :: listener
        type(connection_t) :: here, there
        character(len=:), allocatable :: text
        call network_listen(listener, 0, status, address=address)
        call good(status, 'listen at "' // address // '"')
        call check(listener%port > 0, 'a free port is found')
        call network_connect(here, host, listener%port, status, 5 * SECOND)
        call good(status, 'connect to ' // host)
        call network_accept(there, listener, status, 5 * SECOND)
        call good(status, 'accept')
        call network_send(here, 'question ', status)
        call good(status, 'send')
        call network_receive(there, text, status, 5 * SECOND)
        call good(status, 'receive')
        call check_equal(text, 'question ', 'the text arrives with its last blank')
        call network_send(there, 'answer' // achar(0) // achar(255), status)
        call network_receive(here, text, status, 5 * SECOND)
        call check_equal(text, 'answer' // achar(0) // achar(255), 'the answer arrives with all bytes')
        call close_all(listener, here, there)
    end subroutine talk

    subroutine limits()
        type(listener_t) :: listener
        type(connection_t) :: here, there, nobody
        character(len=:), allocatable :: text
        integer(int64) :: start, passed
        call open_pair(listener, here, there)
        start = time_steady()
        call network_accept(nobody, listener, status, SECOND / 10)
        passed = time_steady() - start
        call check(status%code == STD_ERR_BUSY, 'accept ends at its limit')
        call check(passed >= SECOND / 10 .and. passed < 3 * SECOND, 'after the given time')
        start = time_steady()
        call network_receive(here, text, status, SECOND / 10)
        passed = time_steady() - start
        call check(status%code == STD_ERR_BUSY .and. len(text) == 0, 'receive ends at its limit')
        call check(passed >= SECOND / 10 .and. passed < 3 * SECOND, 'after the given time')
        call network_send(here, repeat('x', 100000000), status, SECOND / 10)
        call check(status%code == STD_ERR_BUSY, 'send ends at its limit if nobody receives')
        call close_all(listener, here, there)
    end subroutine limits

    subroutine failures()
        type(listener_t) :: listener, rival
        type(connection_t) :: connection
        character(len=:), allocatable :: text
        integer :: port
        call network_listen(listener, 0, status)
        port = listener%port
        call network_listen(rival, port, status)
        call check(.not. status%ok(), 'a port belongs to one listener')
        call network_close(listener, status)
        call network_connect(connection, '127.0.0.1', port, status, 5 * SECOND)
        call check(status%code == STD_ERR_NOT_FOUND, 'nobody listens at the port')
        call network_connect(connection, 'no-such-name.invalid', 80, status, 5 * SECOND)
        call check(status%code == STD_ERR_NOT_FOUND, 'a name without address')
        call network_connect(connection, '127.0.0.1', 65536, status)
        call check(status%code == STD_ERR_ARGUMENT, 'no such port')
        call network_connect(connection, '127.0.0.1' // achar(0) // 'x', port, status)
        call check(status%code == STD_ERR_ARGUMENT, 'NUL in a name')
        call network_receive(connection, text, status)
        call check(status%code == STD_ERR_ARGUMENT, 'receive without a connection')
    end subroutine failures

    subroutine large_text()
        !! More than the system holds, so both ends have to take turns.
        integer, parameter :: N = 20000000
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(queue_t) :: queue
        type(event_t) :: event
        character(len=:), allocatable :: text, got
        integer :: k, at
        call open_pair(listener, here, there)
        allocate (character(len=N) :: text, got)
        do k = 1, N
            text(k:k) = achar(modulo(k / 251 + 7 * k, 256))
        end do
        call queue_open(queue, status)
        call queue_write(queue, here, text, 1, status)
        call good(status, 'send by a queue')
        call queue_read(queue, there, 2, status)
        call good(status, 'receive by a queue')
        at = 0
        do
            call queue_wait(queue, event, status, 20 * SECOND)
            if (event%kind == EVENT_NONE .or. .not. status%ok()) exit
            if (event%kind == EVENT_CLOSED) exit
            if (event%kind == EVENT_WRITTEN) then
                call check(event%tag == 1, 'the sender is told')
                call network_finish(here, status)
                call good(status, 'finish')
            end if
            if (event%kind /= EVENT_DATA) cycle
            if (at + len(event%text) <= N) got(at + 1:at + len(event%text)) = event%text
            at = at + len(event%text)
        end do
        call check(event%kind == EVENT_CLOSED .and. event%tag == 2 .and. event%status%ok(), &
            'the end arrives behind the text')
        call check(at == N, 'as many bytes as were sent')
        call check(got == text, 'the same bytes in the same order')
        call network_send(there, 'thanks', status)
        call network_receive(here, text, status, 5 * SECOND)
        call check_equal(text, 'thanks', 'the other direction stays open')
        call queue_close(queue, status)
        call close_all(listener, here, there)
    end subroutine large_text

    subroutine reach(connection, listener)
        type(connection_t), intent(out) :: connection
        type(listener_t), intent(in) :: listener
        if (allocated(listener%name)) then
            call network_connect_local(connection, listener%name, status, 5 * SECOND)
        else
            call network_connect(connection, '127.0.0.1', listener%port, status, 5 * SECOND)
        end if
    end subroutine reach

    subroutine many_at_once(name)
        !! One queue serves all of them, as a server does. Local, if `name` is
        !! not empty.
        character(*), intent(in) :: name
        integer, parameter :: N = 40
        type(listener_t) :: listener
        type(connection_t) :: clients(N), served(N)
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: other
        character(len=:), allocatable :: text
        character(len=8) :: word
        integer :: k, n_served, answered, wrong
        if (len(name) > 0) then
            call network_listen_local(listener, name, status)
        else
            call network_listen(listener, 0, status)
        end if
        call queue_open(queue, status)
        call queue_accept(queue, listener, 1000, status)
        call good(status, 'accept by a queue')
        do k = 1, N
            call reach(clients(k), listener)
            if (.not. status%ok()) exit
            write (word, '(i8)') k
            call network_send(clients(k), word, status)
        end do
        call good(status, 'all clients connect')
        n_served = 0
        answered = 0
        do while (answered < N)
            call queue_wait(queue, event, status, 10 * SECOND)
            if (event%kind == EVENT_NONE .or. .not. status%ok()) exit
            select case (event%kind)
            case (EVENT_CONNECTED)
                n_served = n_served + 1
                served(n_served) = event%connection
                call queue_read(queue, event%connection, n_served, other)
            case (EVENT_DATA)
                call network_send(served(event%tag), 'to ' // event%text, other)
                answered = answered + 1
            end select
        end do
        call check(answered == N, 'all requests arrive')
        wrong = 0
        do k = N, 1, -1
            write (word, '(i8)') k
            call network_receive(clients(k), text, status, 5 * SECOND)
            if (text /= 'to ' // word) wrong = wrong + 1
        end do
        call check(wrong == 0, 'every client gets its own answer')
        call network_close(clients(3), status)
        call queue_wait(queue, event, status, 5 * SECOND)
        call check(event%kind == EVENT_CLOSED, 'the queue reports that a client is gone')
        call queue_remove(queue, 1000)
        call reach(clients(3), listener)
        call queue_wait(queue, event, status, SECOND / 10)
        call check(event%kind == EVENT_NONE, 'a removed listener is silent')
        call queue_close(queue, status)
        do k = 1, N
            call network_close(clients(k), status)
            call network_close(served(k), status)
        end do
        call network_close(listener, status)
    end subroutine many_at_once

    subroutine hold_name(name)
        !! In the started program.
        character(*), intent(in) :: name
        type(listener_t) :: listener
        call network_listen_local(listener, name, status)
        if (.not. status%ok()) error stop 2
    end subroutine hold_name

    subroutine local_names()
        type(listener_t) :: listener, another
        type(connection_t) :: here, there
        type(file_info_t) :: info
        type(job_t) :: job
        type(program_t) :: run
        character(len=:), allocatable :: name, text, own
        type(status_t) :: status_of_own
        integer(int64) :: start
        name = folder // '/n' // achar(195) // achar(188) // ' m'
        call network_connect_local(here, name, status, SECOND)
        call check(status%code == STD_ERR_NOT_FOUND, 'nobody listens at a missing name')
        call network_listen_local(listener, name, status)
        call good(status, 'listen at a name')
        if (system_can(CAN_SET_PERMISSIONS)) then
            call file_info(name, info, status)
            call check(iand(info%permissions, int(o'777')) == int(o'600'), 'the name is for its owner only')
        end if
        call network_listen_local(another, name, status)
        call check(status%code == STD_ERR_BUSY, 'a name belongs to one listener')
        call network_connect_local(here, name, status, SECOND)
        call good(status, 'connect to a name')
        call network_accept(there, listener, status, SECOND)
        call network_partner(there, text, status)
        call program_own(own, status_of_own)
        if (system_name() == 'linux') then
            call check(status%ok() .and. text == own(index(own, '/', back=.true.) + 1:), 'the system names the partner')
        else
            call check(status%code == STD_ERR_UNSUPPORTED, 'this system does not name the partner')
        end if
        call network_send(here, 'bytes ' // achar(0), status)
        call network_finish(here, status)
        call network_receive(there, text, status, SECOND)
        call check_equal(text, 'bytes ' // achar(0), 'bytes arrive unchanged')
        call network_receive(there, text, status, SECOND)
        call check(status%ok() .and. len(text) == 0, 'the other side sees the end')
        call close_all(listener, here, there)
        call check(.not. file_exists(name), 'the name goes with its listener')

        call program_own(job%program, status)
        call job%arguments%push('listen')
        call job%arguments%push(name)
        call program_start(run, job, status)
        start = time_steady()
        do while (time_steady() - start < 10 * SECOND)
            call network_connect_local(here, name, status, SECOND)
            if (status%ok()) exit
            call time_sleep(SECOND / 100)
        end do
        call good(status, 'connect to another program')
        call network_close(here, status)
        call network_listen_local(listener, name, status)
        call check(status%code == STD_ERR_BUSY, 'the name belongs to the other program')
        call program_close(run, status)
        call file_info(name, info, status, follow=.false.)
        call check(status%ok(), 'a stopped program leaves its name')
        call network_connect_local(here, name, status, SECOND)
        call check(status%code == STD_ERR_NOT_FOUND, 'nobody listens there')
        call network_listen_local(listener, name, status)
        call good(status, 'the name of a stopped program is taken over')
        call network_close(listener, status)

        call file_write_all(name, 'text', status)
        call network_listen_local(listener, name, status)
        call check(status%code == STD_ERR_EXISTS .and. file_exists(name), 'an ordinary file is not replaced')
        call network_listen_local(listener, folder // '/' // repeat('x', 100), status)
        call check(status%code == STD_ERR_ARGUMENT, 'a name that is too long is refused')
        call folder_remove_tree(folder, status)
        call good(status, 'the folder is removed')
    end subroutine local_names

    subroutine ends()
        !! Sending to a closed connection is an error and not the end of the
        !! program by a signal.
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(queue_t) :: queue
        type(event_t) :: event
        integer :: k
        call open_pair(listener, here, there)
        call network_close(there, status)
        do k = 1, 100
            call network_send(here, repeat('x', 1000), status, SECOND)
            if (.not. status%ok()) exit
        end do
        call check(status%code == STD_ERR_IO, 'a broken connection is reported')
        call network_close(here, status)
        call network_connect(here, '127.0.0.1', listener%port, status, 5 * SECOND)
        call network_accept(there, listener, status, 5 * SECOND)
        call network_close(there, status)
        call queue_open(queue, status)
        do k = 1, 100
            call queue_write(queue, here, repeat('x', 1000), 1, status)
            call queue_wait(queue, event, status, 5 * SECOND)
            if (event%kind /= EVENT_WRITTEN) exit
        end do
        call check(event%kind == EVENT_CLOSED, 'also by a queue')
        call queue_close(queue, status)
        call close_all(listener, here, there)
    end subroutine ends

    subroutine started_program()
        !! A program that runs on does not keep the connection open.
        type(listener_t) :: listener
        type(connection_t) :: here, there
        type(job_t) :: job
        type(program_t) :: run
        type(status_t) :: started
        character(len=:), allocatable :: text
        integer(int64) :: start
        call open_pair(listener, here, there)
        call program_own(job%program, started)
        call job%arguments%push('sleep')
        call program_start(run, job, started)
        call good(started, 'start a program')
        call network_close(there, status)
        start = time_steady()
        call network_receive(here, text, status, 5 * SECOND)
        call check(status%ok() .and. len(text) == 0, 'the end is seen while the program runs')
        call program_close(run, status)
        call close_all(listener, here, there)
    end subroutine started_program

    subroutine datagrams(address)
        !! Two ports of this program that write to each other.
        character(*), intent(in) :: address
        type(datagrams_t) :: here, there, taken
        character(len=:), allocatable :: text, host
        integer(int64) :: start
        integer :: port
        call datagrams_open(here, status, address=address)
        if (address == '::1' .and. .not. status%ok()) return    ! a computer without IPv6
        call good(status, 'open a port for datagrams')
        call datagrams_open(there, status, address=address)
        call good(status, 'a second one')
        call check(here%port > 0 .and. there%port > 0 .and. here%port /= there%port, 'the system chooses ports')
        call datagrams_open(taken, status, port=here%port, address=address)
        call check(.not. status%ok(), 'a port belongs to one program')
        call datagrams_send(here, 'one', address, there%port, status)
        call good(status, 'send a datagram')
        call datagrams_send(here, repeat('0123456789', 800), address, there%port, status)
        call good(status, 'send a long one')
        call datagrams_receive(there, text, host, port, status, 5 * SECOND)
        call good(status, 'receive a datagram')
        call check_equal(text, 'one', 'each one alone')
        call check_equal(host, address, 'the address of the sender')
        call check(port == here%port, 'and its port')
        call datagrams_receive(there, text, host, port, status, 5 * SECOND)
        call check(text == repeat('0123456789', 800), 'whole')
        call datagrams_send(there, '', host, port, status)
        call good(status, 'answer with an empty one')
        call datagrams_receive(here, text, host, port, status, 5 * SECOND)
        call check(status%ok() .and. len(text) == 0 .and. port == there%port, 'which arrives too')
        call datagrams_send(here, repeat('x', 70000), address, there%port, status)
        call check(.not. status%ok(), 'more than fits is an error')
        port = there%port
        call network_close(there, status)
        call good(status, 'close the port')
        call datagrams_send(here, 'nobody', address, port, status)
        call good(status, 'nobody says that nobody is there')
        start = time_steady()
        call datagrams_receive(here, text, host, port, status, SECOND / 5)
        call check(status%code == STD_ERR_BUSY .and. time_steady() - start < 2 * SECOND, 'a limit for the next one')
        call datagrams_send(here, 'x', 'no such host.invalid', 9, status)
        call check(status%code == STD_ERR_NOT_FOUND, 'an unknown host')
        call network_close(here, status)
        call datagrams_send(here, 'x', address, 9, status)
        call check(status%code == STD_ERR_ARGUMENT, 'a closed port')
    end subroutine datagrams

    subroutine group()
        !! Two programs share a port and both hear what is sent to the group.
        !! The port is that of mDNS, which firewalls leave open.
        character(*), parameter :: ALL = '239.255.77.77'
        type(datagrams_t) :: first, other, sender
        character(len=:), allocatable :: text, host
        integer :: port
        call datagrams_open(first, status, port=5353, address='0.0.0.0', group=ALL)
        if (.not. status%ok()) return                           ! a computer without a network
        call datagrams_open(other, status, port=first%port, address='0.0.0.0', group=ALL)
        call good(status, 'two have the same port')
        call datagrams_open(sender, status, address='0.0.0.0')
        call datagrams_send(sender, 'to all', ALL, first%port, status)
        if (status%ok()) then
            call datagrams_receive(first, text, host, port, status, 5 * SECOND)
            call check(status%ok() .and. text == 'to all' .and. port == sender%port, 'the first one hears it')
            call datagrams_receive(other, text, host, port, status, 5 * SECOND)
            call check(status%ok() .and. text == 'to all' .and. port == sender%port, 'the second one too')
        end if
        call network_close(first, status)
        call network_close(other, status)
        call network_close(sender, status)
        call datagrams_open(first, status, address='0.0.0.0', group='127.0.0.1')
        call check(.not. status%ok(), 'an address of one computer is no group')
    end subroutine group

end program test_network
