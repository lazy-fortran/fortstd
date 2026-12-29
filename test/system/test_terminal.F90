program test_terminal
    !! The test starts itself in new terminals. The started copy tells what
    !! arrives there, and the first one types and reads the screen.
    use iso_fortran_env, only: int64
    use fortstd_program
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system, only: program_own, system_can, system_is_terminal, CAN_USE_TERMINAL, &
        file_write_all, file_set_permissions, file_remove, folder_temporary, random_name, system_set_variable
    use fortstd_terminal
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, test_assert
    implicit none

    integer(int64), parameter :: SECOND = 1000000000_int64
    integer, parameter :: SCREEN = 1, KEYS = 2, ENDING = 3
    character(*), parameter :: CR = achar(13), ESCAPE = achar(27)
    type(status_t) :: status
    type(test_suite_t) :: suite
    type(string_list_t) :: arguments
    type(program_t) :: run
    type(queue_t) :: queue
    character(len=:), allocatable :: seen
    logical :: has_closed, has_ended

    call program_arguments(arguments)
    if (arguments%n > 0) then
        select case (arguments%items(1)%s)
        case ('read'); call answer(with_queue=.false.)
        case ('queue'); call answer(with_queue=.true.)
        case ('leave'); call leave_open()
        case ('line'); call read_line()
        case ('none'); call find_none()
        case ('wait'); call wait_for_line()
        end select
        stop
    end if
    call test_suite_init(suite, 'terminal')
    call default_shell()
    if (system_can(CAN_USE_TERMINAL)) then
        call conversation('read')
        call conversation('queue')
        call mode_returns()
        call hang_up()
        call failures()
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine default_shell()
#ifdef FORTSTD_FORTOS
        call test_assert(suite, terminal_default_shell() == 'shell', 'native shell')
#else
#ifdef FORTSTD_WINDOWS
        character(*), parameter :: variable = 'COMSPEC', fallback = 'cmd.exe'
#else
        character(*), parameter :: variable = 'SHELL', fallback = '/bin/sh'
#endif
        character(len=:), allocatable :: original
        character(*), parameter :: selected = 'shell-' // repeat('x', 520)
        integer :: length, found

        call get_environment_variable(variable, length=length, status=found)
        if (found == 0) then
            allocate(character(length) :: original)
            call get_environment_variable(variable, value=original)
        end if
        call system_set_variable(variable, selected, status)
        call test_assert(suite, status%ok() .and. terminal_default_shell() == selected, 'configured shell')
        call system_set_variable(variable, status=status)
        call test_assert(suite, status%ok() .and. terminal_default_shell() == fallback, 'default shell')
        if (allocated(original)) call system_set_variable(variable, original, status)
#endif
    end subroutine default_shell

    ! in the new terminal

    subroutine answer(with_queue)
        logical, intent(in) :: with_queue
        type(terminal_t) :: terminal, another
        type(event_t) :: event
        type(queue_t) :: queue
        character(len=:), allocatable :: text
        logical :: resized
        call terminal_open(terminal, status)
        if (.not. status%ok()) error stop 2
        call terminal_open(another, status)
        if (status%code /= STD_ERR_BUSY) error stop 3
        if (.not. all([system_is_terminal(0), system_is_terminal(1), system_is_terminal(2)])) error stop 4
        call terminal_read(terminal, text, resized, status, limit=SECOND / 100)
        do while (status%ok())      ! Windows may tell its size at the start
            call terminal_read(terminal, text, resized, status, limit=SECOND / 10)
        end do
        if (status%code /= STD_ERR_BUSY) error stop 5
        ! all moves and buttons of the mouse, as numbers
        call terminal_write(terminal, ESCAPE // '[?1003h' // ESCAPE // '[?1006h', status)
        call tell_size(terminal, 'ready')
        if (with_queue) then
            call queue_open(queue, status)
            call queue_read(queue, terminal, 7, status)
            if (.not. status%ok()) error stop 6
        end if
        do
            if (with_queue) then
                call queue_wait(queue, event, status, limit=20 * SECOND)
                if (event%tag /= 7) error stop 7
                resized = event%kind == EVENT_RESIZED
                text = ''
                if (event%kind == EVENT_DATA) text = event%text
            else
                call terminal_read(terminal, text, resized, status, limit=20 * SECOND)
            end if
            if (.not. status%ok()) error stop 8
            if (resized) then
                call tell_size(terminal, 'changed')
            else
                call tell_codes(terminal, text)
                if (index(text, 'q') > 0) exit
            end if
        end do
        if (with_queue) call queue_close(queue, status)
        call terminal_close(terminal, status)
        if (.not. status%ok()) error stop 9
        call terminal_open(terminal, status)
        if (.not. status%ok()) error stop 10
        call terminal_close(terminal, status)
        stop 21
    end subroutine answer

    subroutine tell_size(terminal, word)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: word
        type(terminal_size_t) :: size
        character(len=80) :: line
        call terminal_size(terminal, size, status)
        if (.not. status%ok()) error stop 11
        write (line, '(a,1x,i0,a,i0)') word, size%columns, 'x', size%rows
        call terminal_write(terminal, trim(line) // ';' // CR // new_line('a'), status)
        if (.not. status%ok()) error stop 12
    end subroutine tell_size

    subroutine tell_codes(terminal, text)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: text
        character(len=8) :: code
        integer :: k
        do k = 1, len(text)
            write (code, '(i0)') iachar(text(k:k))
            call terminal_write(terminal, trim(code) // ',', status)
        end do
    end subroutine tell_codes

    subroutine leave_open()
        type(terminal_t) :: terminal
        call terminal_open(terminal, status)
        if (.not. status%ok()) error stop 2
        error stop 5
    end subroutine leave_open

    subroutine read_line()
        !! After a program that did not close the terminal, lines work again.
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=80) :: line
        call own_job(job, 'leave')
        job%terminal = .true.
        job%input%kind = STREAM_SAME
        call program_run(job, result, status)
        if (.not. status%ok() .or. result%exit_code /= 5) error stop 13
        write (*, '(a)') 'type;'
        flush (6)
        read (*, '(a)') line
        write (*, '(a)') 'line=' // trim(line) // ';'
    end subroutine read_line

    subroutine find_none()
        type(terminal_t) :: terminal
        call terminal_open(terminal, status)
        if (status%code == STD_ERR_NOT_FOUND) stop 22
        error stop 2
    end subroutine find_none

    subroutine wait_for_line()
        character(len=80) :: line
        write (*, '(a)') 'waiting;'
        flush (6)
        read (*, '(a)') line
    end subroutine wait_for_line

    ! outside of it

    subroutine own_job(job, word)
        type(job_t), intent(out) :: job
        character(*), intent(in) :: word
        call program_own(job%program, status)
        call job%arguments%push(word)
    end subroutine own_job

    subroutine begin(word)
        character(*), intent(in) :: word
        type(job_t) :: job
        call own_job(job, word)
        job%new_terminal = terminal_size_t(columns=90, rows=31)
        seen = ''
        has_closed = .false.
        has_ended = .false.
        call queue_open(queue, status)
        call program_start(run, job, status)
        call good(word // ': the program starts in a new terminal')
        call queue_read(queue, run%output, SCREEN, status)
        call queue_program(queue, run, ENDING, status)
    end subroutine begin

    subroutine type_keys(text)
        character(*), intent(in) :: text
        call queue_write(queue, run%input, text, KEYS, status)
        if (.not. status%ok()) call good('keys are sent')
    end subroutine type_keys

    subroutine expect(text, what)
        character(*), intent(in) :: text, what
        type(event_t) :: event
        do while (index(seen, text) == 0 .and. .not. (has_closed .and. has_ended))
            call queue_wait(queue, event, status, limit=10 * SECOND)
            if (event%kind == EVENT_NONE) exit
            call note(event)
        end do
        call test_assert(suite, index(seen, text) > 0, what, 'seen: ' // visible(seen))
        seen = seen(index(seen, text) + merge(len(text), 1, index(seen, text) > 0):)
    end subroutine expect

    subroutine note(event)
        type(event_t), intent(in) :: event
        if (event%kind == EVENT_DATA) seen = seen // event%text
        if (event%tag == SCREEN .and. event%kind == EVENT_CLOSED) has_closed = .true.
        if (event%kind == EVENT_ENDED) has_ended = .true.
    end subroutine note

    subroutine finish(exit_code, what)
        integer, intent(in) :: exit_code
        character(*), intent(in) :: what
        type(program_result_t) :: result
        type(event_t) :: event
        character(len=20) :: number
        do while (.not. (has_closed .and. has_ended))
            call queue_wait(queue, event, status, limit=10 * SECOND)
            if (event%kind == EVENT_NONE) exit
            call note(event)
        end do
        call test_assert(suite, has_closed, what // ': the end of the screen arrives')
        call program_result(run, result, status)
        write (number, '(i0)') result%exit_code
        call test_assert(suite, status%ok() .and. result%exit_code == exit_code, &
            what // ': the program ends as expected', 'exit code ' // trim(number) // ' ' // visible(seen))
        call queue_close(queue, status)
        call program_close(run, status)
        call good(what // ': the terminal is closed')
    end subroutine finish

    subroutine conversation(word)
        character(*), intent(in) :: word
        call begin(word)
        call expect('ready 90x31;', word // ': the program sees the size it was started with')
        call type_keys('x')
        call expect('120,', word // ': a key arrives without the end of a line')
        call type_keys(CR)
        call expect('13,', word // ': the enter key arrives unchanged')
        call type_keys(achar(3))
        call expect('3,', word // ': control-C is a key')
        call type_keys(achar(195) // achar(188))
        call expect('195,188,', word // ': a letter beyond ASCII arrives as UTF-8')
        call type_keys(ESCAPE // '[A')
        call expect('27,91,65,', word // ': an arrow key is an escape sequence')
        call type_keys(ESCAPE // '[<0;5;7M')
        call expect('27,91,60,48,59,53,59,55,77,', word // ': a press of the mouse arrives')
        call program_resize(run, terminal_size_t(columns=101, rows=42), status)
        call good(word // ': the terminal gets another size')
        call expect('changed 101x42;', word // ': the program notices it')
        call type_keys('q')
        call finish(21, word)
    end subroutine conversation

    subroutine mode_returns()
        call begin('line')
        call expect('type;', 'line: a program left the terminal open and ended')
        call type_keys('hallo' // CR)
        call expect('line=hallo;', 'line: the next program reads lines as before')
        call finish(0, 'line')
    end subroutine mode_returns

    subroutine hang_up()
        type(program_result_t) :: result
        call begin('wait')
        call expect('waiting;', 'wait: the program reads')
        call program_stop(run, status, politely=.true.)
        call program_result(run, result, status, wait=.true.)
#ifdef FORTSTD_WINDOWS
        call test_assert(suite, result%stopped, 'wait: the program is stopped')
#else
        call test_assert(suite, result%exit_code == 129, 'wait: the program is told that its terminal closes')
#endif
        call queue_close(queue, status)
        call program_close(run, status)
    end subroutine hang_up

    subroutine failures()
        type(terminal_t) :: terminal
        type(terminal_size_t) :: size
        type(job_t) :: job
        type(program_t) :: other
        type(program_result_t) :: result
        character(len=:), allocatable :: broken, name
        call terminal_size(terminal, size, status)
        call test_assert(suite, status%code == STD_ERR_ARGUMENT, 'a terminal has to be opened first')
        call program_resize(other, size, status)
        call test_assert(suite, status%code == STD_ERR_ARGUMENT, 'only a new terminal gets another size')
        call own_job(job, 'none')
#ifndef FORTSTD_WINDOWS
        ! Windows gives such a program a console that nobody sees.
        call program_run(job, result, status, limit=20 * SECOND)
        call test_assert(suite, result%exit_code == 22, 'a program without a terminal is told so')
#endif
        allocate (job%new_terminal)
        call folder_temporary(broken)
        call random_name(name, status)
        broken = broken // '/' // name // '.exe'
        call file_write_all(broken, 'no program', status)
        call file_set_permissions(broken, int(o'700'), status)
        job%program = broken
        call program_start(other, job, status)
        call test_assert(suite, status%code == STD_ERR_IO, 'a program that cannot start is reported', &
            status%message)
        call file_remove(broken, status)
        call own_job(job, 'none')
        allocate (job%new_terminal)
        job%terminal = .true.
        call program_start(other, job, status)
        call test_assert(suite, status%code == STD_ERR_ARGUMENT, 'the terminal is new or the one of the caller')
    end subroutine failures

    subroutine good(what)
        character(*), intent(in) :: what
        if (status%ok()) then
            call test_assert(suite, .true., what)
        else
            call test_assert(suite, .false., what, status%message)
        end if
    end subroutine good

    function visible(text) result(shown)
        character(*), intent(in) :: text
        character(len=:), allocatable :: shown
        character(len=8) :: code
        integer :: k
        shown = ''
        do k = 1, len(text)
            if (iachar(text(k:k)) >= 32 .and. iachar(text(k:k)) < 127) then
                shown = shown // text(k:k)
            else
                write (code, '("<",i0,">")') iachar(text(k:k))
                shown = shown // trim(code)
            end if
        end do
    end function visible

end program test_terminal
