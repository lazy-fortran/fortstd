program test_fortos
    !! Programs, queues, services and common memory on FortOS. The same file
    !! `shell` is the test and the programs that it starts. FortOS runs it with
    !! `make test-program` of its repository. Elsewhere there is nothing to do.
#ifdef FORTSTD_FORTOS
    use iso_fortran_env, only: int8, int64
    use fortstd_network
    use fortstd_program
    use fortstd_shared
    use fortstd_status
    use fortstd_system
    use fortstd_terminal
    use fortstd_wait_fortos, only: wait_for_any
    implicit none
    character(len=*), parameter :: SERVICE = "test desktop"
    integer(int64), parameter :: BYTES = 8294400, SECOND = 1000000000_int64
    character(len=16) :: part
    integer :: failures = 0

    part = ""
    if (command_argument_count() > 0) call get_command_argument(1, part)
    select case (part)
    case ("capitals")
        call write_capitals()
        stop 3, quiet=.true.
    case ("window")
        call be_window()
    case ("sleep")
        call time_sleep(100 * SECOND)
    case default
        call test_run()
        call test_terminal()
        call test_window()
        call test_waiting()
        if (failures == 0) print "(a)", "All of fortstd works"
        if (failures > 0) print "(a)", "Not all of fortstd works"
        flush (6)
        call time_sleep(100 * SECOND)
    end select

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(*), intent(in) :: what
        if (.not. is_right) failures = failures + 1
        if (is_right) print "(a)", "ok: " // what
        if (.not. is_right) print "(a)", "wrong: " // what
        flush (6)
    end subroutine check

    ! ------ The programs that are started

    subroutine write_capitals()
        character(len=:), allocatable :: text
        type(terminal_t) :: terminal
        type(status_t) :: status
        logical :: ended
        integer :: k
        call terminal_open(terminal, status)
        do
            call input_read(text, ended, status)
            if (ended .or. .not. status%ok()) return
            do k = 1, len(text)
                if (text(k:k) >= "a" .and. text(k:k) <= "z") text(k:k) = achar(iachar(text(k:k)) - 32)
            end do
            call terminal_write(terminal, text, status)
        end do
    end subroutine write_capitals

    subroutine be_window()
        !! Gives two common memories to the other side, which answers by
        !! changing the second one.
        type(connection_t) :: desktop
        type(shared_memory_t) :: picture, note
        integer(int8), pointer, contiguous :: a(:), b(:)
        character(len=:), allocatable :: text
        type(status_t) :: status
        call network_connect_local(desktop, SERVICE, status, limit=SECOND)
        if (.not. status%ok()) error stop 4
        call shared_create(picture, BYTES, "first", status)
        if (status%ok()) call shared_create(note, 100_int64, "second", status)
        if (.not. status%ok()) error stop 5
        call shared_bytes(picture, a)
        call shared_bytes(note, b)
        a = 7_int8
        a(BYTES) = 9_int8
        b = 1_int8
        call network_send(desktop, "one ", status, limit=SECOND, memory=picture)
        if (status%ok()) call network_send(desktop, "two ", status, limit=SECOND, memory=note)
        if (.not. status%ok()) error stop 6
        call network_receive(desktop, text, status, limit=5 * SECOND)
        if (text /= "seen" .or. b(100) /= 42_int8 .or. b(1) /= 1_int8) error stop 7
    end subroutine be_window

    ! ------ The tests

    subroutine test_run()
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        character(len=200000) :: long
        character(len=:), allocatable :: output
        integer :: k
        do k = 1, len(long)
            long(k:k) = achar(iachar("a") + modulo(k * k, 26))
        end do
        job%program = "shell"
        call job%arguments%push("capitals")
        call program_run(job, result, status, input=long, output=output, limit=20 * SECOND)
        call check(status%ok(), "a program runs: " // text_of(status))
        call check(len(output) == len(long), "its whole output arrives")
        if (len(output) == len(long)) then
            do k = 1, len(long)
                if (iachar(output(k:k)) /= iachar(long(k:k)) - 32) exit
            end do
            call check(k > len(long), "in its order")
        end if
        call check(result%exit_code == 3 .and. .not. result%stopped, "its exit code")
        call program_run(job, result, status, output=output, limit=20 * SECOND)
        call check(status%ok() .and. result%exit_code == 3 .and. len(output) == 0, "a program without an input")
        job%program = "nobody"
        call program_run(job, result, status)
        call check(status%code == STD_ERR_NOT_FOUND, "a program that is not there")
    end subroutine test_run

    subroutine test_terminal()
        type(job_t) :: job
        type(program_t) :: run
        type(program_result_t) :: result
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: status
        character(len=:), allocatable :: seen
        logical :: written, closed, ended
        integer :: k
        job%program = "shell"
        call job%arguments%push("capitals")
        job%new_terminal = terminal_size_t(80, 25)
        call program_start(run, job, status)
        call check(status%ok(), "a program in a terminal: " // text_of(status))
        call queue_open(queue, status)
        call queue_read(queue, run%output, 1, status)
        call queue_program(queue, run, 2, status)
        call queue_write(queue, run%input, "typed", 3, status)
        seen = ""
        written = .false.
        do k = 1, 20
            call queue_wait(queue, event, status, limit=5 * SECOND)
            if (event%kind == EVENT_NONE) exit
            if (event%kind == EVENT_WRITTEN .and. event%tag == 3) written = .true.
            if (event%kind == EVENT_DATA .and. event%tag == 1) seen = seen // event%text
            if (seen == "TYPED" .and. written) exit
        end do
        call check(seen == "TYPED" .and. written, "keys go in and letters come out: " // seen)
        call program_result(run, result, status)
        call check(status%code == STD_ERR_BUSY, "it is still running")
        call program_stop(run, status)
        closed = .false.
        ended = .false.
        do k = 1, 4
            call queue_wait(queue, event, status, limit=5 * SECOND)
            if (event%kind == EVENT_CLOSED .and. event%tag == 1) closed = .true.
            if (event%kind == EVENT_ENDED .and. event%tag == 2) ended = .true.
            if (closed .and. ended) exit
        end do
        call check(closed .and. ended, "its end and that of its output")
        call program_result(run, result, status)
        call check(status%ok() .and. result%stopped, "it was stopped")
        call queue_close(queue, status)
        call program_close(run, status)
    end subroutine test_terminal

    subroutine test_window()
        type(listener_t) :: listener, other
        type(connection_t) :: window
        type(queue_t) :: queue
        type(event_t) :: event
        type(job_t) :: job
        type(program_t) :: run
        type(program_result_t) :: result
        type(status_t) :: status
        type(shared_memory_t) :: picture, note
        integer(int8), pointer, contiguous :: a(:), b(:)
        integer(int64), allocatable :: came(:)
        character(len=:), allocatable :: text
        integer :: k
        call network_connect_local(window, SERVICE, status)
        call check(status%code == STD_ERR_NOT_FOUND, "nobody offers the service yet")
        call network_listen_local(listener, SERVICE, status)
        call check(status%ok(), "a service: " // text_of(status))
        call network_listen_local(other, SERVICE, status)
        call check(status%code == STD_ERR_BUSY, "a name belongs to one service")
        call queue_open(queue, status)
        call queue_accept(queue, listener, 1, status)
        job%program = "shell"
        call job%arguments%push("window")
        call program_start(run, job, status)
        text = ""
        allocate (came(0))
        do k = 1, 20
            call queue_wait(queue, event, status, limit=5 * SECOND)
            if (event%kind == EVENT_NONE) exit
            if (event%kind == EVENT_CONNECTED) then
                window = event%connection
                call queue_read(queue, window, 2, status)
            end if
            if (event%kind == EVENT_DATA) then
                text = text // event%text
                if (allocated(event%memory)) came = [came, event%memory]
            end if
            if (text == "one two ") exit
        end do
        call check(text == "one two " .and. size(came) == 2, "two messages with common memory")
        if (size(came) /= 2) return
        call shared_open(picture, "", BYTES, .false., status, handle_in=came(1))
        call shared_open(note, "", 100_int64, .true., status, handle_in=came(2))
        call shared_bytes(picture, a)
        call shared_bytes(note, b)
        call check(a(1) == 7_int8 .and. a(BYTES) == 9_int8 .and. b(100) == 1_int8, "their content in the right order")
        b(100) = 42_int8
        call network_send(window, "seen", status, limit=SECOND)
        call program_result(run, result, status, wait=.true.)
        call check(status%ok() .and. result%exit_code == 0, "the other side sees the change")
        call queue_wait(queue, event, status, limit=5 * SECOND)
        call check(event%kind == EVENT_CLOSED .and. event%tag == 2, "its connection ends with it")
        call check(a(1) == 7_int8, "the memory stays for who has mapped it")
        call shared_close(picture, status)
        call shared_close(note, status)
        call network_close(window, status)
        call queue_close(queue, status)
        call network_close(listener, status)
        call network_listen_local(other, SERVICE, status)
        call check(status%ok(), "the name is free again")
        call network_close(other, status)
    end subroutine test_window

    subroutine test_waiting()
        type(queue_t) :: queue, other
        type(event_t) :: event
        type(job_t) :: job
        type(program_t) :: run
        type(status_t) :: status
        integer(int64) :: before
        call queue_open(queue, status)
        before = time_steady()
        call queue_wait(queue, event, status, limit=SECOND / 5)
        call check(event%kind == EVENT_NONE .and. time_steady() - before >= SECOND / 5, "a limit of a wait")
        call queue_wake(queue, status)
        call queue_wait(queue, event, status, limit=5 * SECOND)
        call check(event%kind == EVENT_WOKEN, "a wake before the wait")
        job%program = "shell"
        call job%arguments%push("sleep")
        call program_start(run, job, status)
        call queue_open(other, status)
        call queue_program(other, run, 1, status)
        call check(.not. wait_for_any(SECOND / 10, .false.), "nothing has happened in any queue")
        call program_stop(run, status)
        call check(wait_for_any(5 * SECOND, .false.), "the end of a program ends the wait for any queue")
        call queue_wait(queue, event, status, limit=0_int64)
        call check(event%kind == EVENT_NONE, "and belongs to its own queue alone")
        call queue_close(other, status)
        call program_close(run, status)
        call check(.not. wait_for_any(SECOND / 10, .false.), "a closed queue wakes nobody")
        call queue_close(queue, status)
    end subroutine test_waiting

    function text_of(status) result(text)
        type(status_t), intent(in) :: status
        character(len=:), allocatable :: text
        text = ""
        if (allocated(status%message)) text = status%message
    end function text_of
#endif
end program test_fortos
