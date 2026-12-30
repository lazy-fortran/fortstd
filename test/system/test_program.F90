module starts
    !! What the threads of the test do, since that has to be a module procedure.
    use iso_c_binding, only: c_ptr, c_f_pointer
    use iso_fortran_env, only: int64
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    implicit none

    type :: starts_t
        type(job_t) :: job
        logical :: is_right(400) = .false.
    end type starts_t

contains

    recursive subroutine start_one(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(starts_t), pointer :: starts
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        character(len=mod(int(item) * 997, 3000)) :: text
        character(len=:), allocatable :: output
        call c_f_pointer(context, starts)
        text = repeat('x', len(text))
        job = starts%job
        call job%arguments%push(text)
        call program_run(job, result, status, output=output)
        if (.not. status%ok()) return
        starts%is_right(item) = result%exit_code == 0 .and. index(output, '[' // text // ']') == 1 .and. &
            verify(output(len(text) + 3:), achar(13) // achar(10)) == 0
    end subroutine start_one

end module starts

program test_program
    !! Programs, pipes and waiting. This program starts itself as the other
    !! program, so that the tests need no tool of the system.
    use iso_c_binding, only: c_int, c_long, c_null_char, c_loc
    use iso_fortran_env, only: int64, error_unit, output_unit
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortstd_program
    use fortstd_parallel, only: parallel_do
    use starts, only: starts_t, start_one
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str, test_assert_equal_int
    implicit none

    interface
#ifndef FORTSTD_FORTOS
        subroutine c_abort() bind(C, name='abort')
        end subroutine c_abort
#endif

#ifdef FORTSTD_POSIX
        function c_setpgid(pid, group) bind(C, name='setpgid') result(rc)
            import :: c_int
            integer(c_int), value :: pid, group
            integer(c_int) :: rc
        end function c_setpgid
#endif

#ifdef FORTSTD_LINUX
        function c_prctl(option, value, a, b, c) bind(C, name='prctl') result(rc)
            import :: c_int, c_long
            integer(c_int), value :: option
            integer(c_long), value :: value, a, b, c
            integer(c_int) :: rc
        end function c_prctl

        function c_waitpid(pid, status, options) bind(C, name='waitpid') result(found)
            import :: c_int
            integer(c_int), value :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int) :: found
        end function c_waitpid
#endif
    end interface

    integer(int64), parameter :: SECOND = 1000000000_int64, MIB = 1048576_int64
    character(*), parameter :: UMLAUT = char(195) // char(164)
    type(test_suite_t) :: suite
    type(status_t) :: st
    type(string_list_t) :: arguments
    character(len=:), allocatable :: self, base, role
    integer :: length

    call get_command_argument(0, length=length)
    allocate (character(len=length) :: self)
    call get_command_argument(0, self)
    call program_arguments(arguments)
    call get_argument(1, role)
    ! no STOP, since Flang reports that on the error output
    if (role == 'as') then
        call act()
    else
        call test()
    end if

contains

#ifdef FORTSTD_FORTOS
    subroutine c_abort()
        !! FortOS has no C library.
        error stop
    end subroutine c_abort

#endif
    subroutine test()
        call test_suite_init(suite, 'fortstd_program')
        if (.not. system_can(CAN_START_PROGRAMS)) then
            call test_unsupported()
        else
            call folder_create_temporary('fortstd ' // UMLAUT // ' ', base, st)
            call test_assert(suite, st%ok(), 'temporary folder', message(st))
            call test_text()
            call test_exit_codes()
            call test_arguments()
            call test_environment()
            call test_cores()
            call test_folder()
            call test_files()
            call test_common_log()
#ifdef FORTSTD_LINUX
            call test_adopted()
#endif
            call test_large()
            call test_unread_input()
            call test_limit()
            call test_descendants()
            call test_ended_caller()
            call test_hold()
            call test_replace()
            call test_caught_stop()
            call test_exchanged()
            call test_usage()
            call test_dialogue()
            call test_own_input()
            call test_endless_limit()
            call test_several()
            call test_threads()
            call test_wake()
            call test_errors()
            call folder_remove_tree(base, st)
            call test_assert(suite, st%ok(), 'nobody uses the folder any more', message(st))
        end if
        call test_suite_summary(suite)
        call test_suite_exit(suite)
    end subroutine test

    ! the other program

    subroutine act()
        character(len=:), allocatable :: what, text, how
        character(len=1000) :: line
        type(program_t) :: child
        type(job_t) :: job
        type(file_t) :: lock
        type(file_info_t) :: info, same
        integer :: k, n, ios
        integer(int64) :: before, limit
        logical :: ended
        real(kind(1d0)) :: x
        real, allocatable :: filled(:)
        call get_argument(2, what)
        select case (what)
        case ('echo')
            do
                read (*, '(a)', iostat=ios) line
                if (ios /= 0) exit
                write (*, '(a)') 'got ' // trim(line)
                flush (output_unit)
            end do
            write (error_unit, '(a)') 'done'
        case ('listen')
            do
                before = time_steady()
                limit = SECOND / 5
                if (arguments%n > 2) limit = huge(limit)
                call input_read(text, ended, st, limit)
                if (ended .or. .not. st%ok()) exit
                if (len(text) == 0) then
                    write (*, '(a,l1)') 'silence ', time_steady() - before >= SECOND / 5
                else
                    write (*, '(a,*(1x,i0))') 'heard', (iachar(text(k:k)), k = 1, len(text))
                end if
                flush (output_unit)
            end do
            write (*, '(a,2(1x,i0))') 'end', st%code, len(text)
        case ('exit')
            call get_argument(3, text)
            read (text, *) k
            select case (k)
            case (3); stop 3
            case (200); error stop 200
            end select
        case ('arguments')
            do k = 3, arguments%n
                call get_argument(k, text)
                write (*, '(3a)') '[', text, ']'
            end do
        case ('variable')
            call get_argument(3, text)
            call get_environment_variable(text, length=n, status=ios)
            line = ''
            if (n > 0) call get_environment_variable(text, line)
            write (*, '(i0,1x,a)') ios, trim(line)
        case ('here')
            open (newunit=n, file='made here', status='new')
            write (n, '(a)') 'x'
            close (n)
        case ('much')
            ! more than any pipe holds, on both streams
            do k = 1, 40000
                write (*, '(a,i0.8)') 'output of a long program, line ', k
                write (error_unit, '(a,i0.8)') 'error, line ', k
            end do
        case ('sleep')
            call get_argument(3, text)
            read (text, *) k
            call time_sleep(k * SECOND / 1000)
        case ('until asked')
            call system_catch_stop(st)
            write (*, '(l1)') st%ok()
            flush (output_unit)
            do while (.not. system_stop_requested())
                call time_sleep(SECOND / 100)
            end do
            write (*, '(a)') 'asked'
            flush (output_unit)
            do      ! until it is asked again
                call time_sleep(SECOND / 100)
            end do
        case ('exchanged')
            ! its file leaves the name and another file takes it
            call program_own(text, st)
            call file_copy(text, text // '.other', st)
            call name_rename(text // '.other', text, st)
            call file_info(text, info, st)
            call program_open_own(lock, st)
            write (*, '(i0)') st%code
            if (.not. st%ok()) return
            call file_info(lock, same, st)
            write (*, '(2(l1,1x))') same%id /= info%id, same%size == info%size
        case ('cores')
            print '(i0)', system_cores()
        case ('busy')
            allocate (filled(int(80 * MIB / 4)))
            filled = 1.0
            x = 0
            do while (time_steady() >= 0)
                do k = 1, size(filled), 7
                    x = x + sin(real(k, kind(x))) * filled(k)
                end do
                call cpu_time(filled(1))
                if (filled(1) > 0.3) exit
            end do
            write (*, *) x
        case ('leader')
            ! as a shell with job control does
            job = self_as('grouped', arguments%items(3)%s)
            job%terminal = .true.
            job%leave_descendants = .true.
            call program_start(child, job, st)
            do while (.not. file_exists(arguments%items(3)%s))
                call time_sleep(SECOND / 100)
            end do
        case ('parent')
            ! starts a program that would run for long, then ends or stays
            job%program = self
            call job%arguments%push('as')
            call job%arguments%push('ticker')
            call get_argument(3, text)
            call job%arguments%push(text)
            call get_argument(4, how)
            ! as a shell starts it, or as this interface does
            job%terminal = how == 'ends'
            job%leave_descendants = .true.
            call program_start(child, job, st)
            if (.not. st%ok()) error stop 'cannot start'
            do while (.not. file_exists(text))
                call time_sleep(SECOND / 100)
            end do
            write (*, '(a)') 'ready'
            flush (output_unit)
            if (how == 'stays') call time_sleep(60 * SECOND)
        case ('crash')
            ! ends at once while its programs run
            do k = 3, 4
                job = self_as('ticker', arguments%items(k)%s)
                if (k == 4) job = self_as('parent', arguments%items(k)%s, 'stays')
                call program_start(child, job, st)
                if (.not. st%ok()) error stop 'cannot start'
                do while (.not. file_exists(arguments%items(k)%s))
                    call time_sleep(SECOND / 100)
                end do
            end do
            write (*, '(a)') 'ready'
            flush (output_unit)
            call c_abort()
        case ('crash with lock')
            ! holds the lock only after the start of its program
            job = self_as('ticker', arguments%items(4)%s)
            if (arguments%n > 4) job = self_as('parent', arguments%items(4)%s, arguments%items(5)%s)
            call program_start(child, job, st)
            call file_open(lock, arguments%items(3)%s, OPEN_READ_WRITE, st, CREATE_IF_MISSING)
            call file_lock(lock, st)
            call program_hold(lock, st)
            if (.not. st%ok()) error stop 'cannot hold'
            do while (.not. file_exists(arguments%items(4)%s))
                call time_sleep(SECOND / 100)
            end do
            call c_abort()
        case ('replace')
            call program_start(child, self_as('ticker', arguments%items(3)%s), st)
            do while (.not. file_exists(arguments%items(3)%s))
                call time_sleep(SECOND / 100)
            end do
            write (*, '(i0)') system_process_id()
            flush (output_unit)
            job = self_as('number', 'as ' // UMLAUT)
            allocate (job%environment)
            call job%environment%push('FORTSTD_NEW=yes')
            call program_replace(job, st)
            write (*, '(i0)') st%code
        case ('number')
            call get_environment_variable('FORTSTD_NEW', line)
            write (*, '(i0,1x,a,1x,a)') system_process_id(), arguments%items(3)%s, trim(line)
        case ('hold')
            ! uses time, memory and disk, and then waits for the end of its input
            allocate (filled(int(80 * MIB / 4)))
            filled = 1.0
            x = 0
            do
                do k = 1, size(filled), 7
                    x = x + sin(real(k, kind(x))) * filled(k)
                end do
                call cpu_time(filled(1))
                if (filled(1) > 0.5) exit
            end do
            call get_argument(3, text)
            how = repeat('x', int(4 * MIB))
            call file_write_all(text, how, st)
            write (*, '(a,l1)') 'ready ', x > 0 .and. st%ok()
            flush (output_unit)
            read (*, '(a)', iostat=ios) line
        case ('ticker', 'grouped')
#ifdef FORTSTD_POSIX
            if (what == 'grouped') then
                if (c_setpgid(0_c_int, 0_c_int) /= 0) error stop 'no group'
            end if
#endif
            call get_argument(3, text)
            if (index(text, 'large') > 0) then
                ! ends slowly and gives its own lock back only then
                call file_open(lock, text // '.lock', OPEN_READ_WRITE, st, CREATE_IF_MISSING)
                call file_lock(lock, st)
#ifdef FORTSTD_LINUX
                ! Large pages would be given back too fast.
                if (c_prctl(41_c_int, 1_c_long, 0_c_long, 0_c_long, 0_c_long) /= 0) error stop 'large pages'
#endif
                allocate (filled(int(400 * MIB / 4)))
                filled = 1.0
            end if
            do k = 1, 6000
                write (line, '(i0)') k
                call file_write_all(text, trim(line), st)
                call time_sleep(SECOND / 100)
            end do
        end select
    end subroutine act

    ! helpers

    subroutine get_argument(k, text)
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: text
        text = ''
        if (k <= arguments%n) text = arguments%items(k)%s
    end subroutine get_argument

    function message(status) result(text)
        type(status_t), intent(in) :: status
        character(len=:), allocatable :: text
        text = ''
        if (allocated(status%message)) text = status%message
    end function message

    function self_as(what, a, b, c) result(job)
        character(*), intent(in) :: what
        character(*), intent(in), optional :: a, b, c
        type(job_t) :: job
        job%program = self
        call job%arguments%push('as')
        call job%arguments%push(what)
        if (present(a)) call job%arguments%push(a)
        if (present(b)) call job%arguments%push(b)
        if (present(c)) call job%arguments%push(c)
    end function self_as

    function plain(text) result(lines)
        !! Without the CR that Windows adds.
        character(*), intent(in) :: text
        character(len=:), allocatable :: lines
        integer :: k, n
        lines = text
        n = 0
        do k = 1, len(text)
            if (text(k:k) == achar(13)) cycle
            n = n + 1
            lines(n:n) = text(k:k)
        end do
        lines = lines(1:n)
    end function plain

    ! tests

    subroutine test_unsupported()
        type(program_t) :: run
        type(queue_t) :: queue
        call program_start(run, self_as('exit', '0'), st)
        call test_assert_equal_int(suite, STD_ERR_UNSUPPORTED, st%code, 'start is refused')
        call queue_open(queue, st)
        call test_assert_equal_int(suite, STD_ERR_UNSUPPORTED, st%code, 'a queue is refused')
        call program_close(run, st)
        call queue_close(queue, st)
        call test_assert(suite, st%ok(), 'close nothing', message(st))
    end subroutine test_unsupported

    subroutine test_text()
        type(program_result_t) :: result
        character(len=:), allocatable :: output, error
        character, parameter :: LF = new_line('a')
        call program_run(self_as('echo'), result, st, 'one' // LF // 'two' // LF, output, error)
        call test_assert(suite, st%ok(), 'run a program', message(st))
        call test_assert_equal_str(suite, 'got one' // LF // 'got two' // LF, plain(output), 'its output')
        call test_assert_equal_str(suite, 'done' // LF, plain(error), 'its error output')
        call test_assert(suite, result%exit_code == 0 .and. .not. result%stopped, 'ended by itself')
    end subroutine test_text

    subroutine test_cores()
        !! A program bound to one processor counts one.
        type(job_t) :: job, own
        type(program_result_t) :: result
        character(len=:), allocatable :: output, taskset
        character(len=200) :: line
        integer :: unit, status, last
        if (system_name() /= 'linux') return
        call program_find('taskset', taskset, st)
        if (.not. st%ok()) return
        open (newunit=unit, file='/proc/self/status', status='old', action='read')
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (index(line, 'Cpus_allowed_list:') == 1) exit
        end do
        close (unit)
        line = adjustl(line(20:))
        last = scan(line, '-, ') - 1
        own = self_as('cores')
        job%program = taskset
        call job%arguments%push('-c')
        call job%arguments%push(line(1:last))
        call job%arguments%push(own%program)
        call job%arguments%push('as')
        call job%arguments%push('cores')
        call program_run(job, result, st, output=output)
        call test_assert_equal_str(suite, '1' // new_line('a'), plain(output), 'bound to one processor')
    end subroutine test_cores

    subroutine test_threads()
        !! Several threads start programs, whose outputs differ in length.
        type(starts_t), target :: starts
        starts%job = self_as('arguments')
        call parallel_do(start_one, size(starts%is_right, kind=int64), 8, c_loc(starts))
        call test_assert_equal_int(suite, size(starts%is_right), count(starts%is_right), 'programs started by threads')
    end subroutine test_threads

    subroutine test_exit_codes()
        type(program_result_t) :: result
        character(len=:), allocatable :: error, output
        call program_run(self_as('exit', '3'), result, st, error=error)
        call test_assert(suite, st%ok() .and. result%exit_code == 3, 'exit code 3', message(st))
        call program_run(self_as('exit', '200'), result, st, error=error)
        call test_assert(suite, st%ok() .and. result%exit_code == 200, 'exit code 200', message(st))
        call test_assert(suite, .not. result%stopped, 'a large exit code is no signal')
        call program_run(self_as('busy'), result, st, output=output)
        call test_assert(suite, result%cpu_time > SECOND / 5 .and. result%cpu_time < 20 * SECOND, 'cpu time')
        call test_assert(suite, result%peak_memory > 80 * MIB .and. result%peak_memory < 400 * MIB, 'memory')
    end subroutine test_exit_codes

    subroutine test_arguments()
        character(len=20) :: given(9)
        integer :: lengths(9), k
        type(job_t) :: job, shell
        type(program_result_t) :: result
        character(len=:), allocatable :: output, expected
        given = [character(len=20) :: '', 'a b', 'ends blank ', 'q"uo"te', 'back\', 'b\"', 'c d\\', '%PATH% $HOME *', UMLAUT]
        lengths = [0, 3, 11, 7, 5, 3, 5, 14, 2]
        job = self_as('arguments')
        expected = ''
        do k = 1, size(given)
            call job%arguments%push(given(k)(1:lengths(k)))
            expected = expected // '[' // given(k)(1:lengths(k)) // ']' // new_line('a')
        end do
        call program_run(job, result, st, output=output)
        call test_assert_equal_str(suite, expected, plain(output), 'arguments arrive unchanged')
        if (system_name() /= 'windows') return
        ! cmd looks for its options in its own name too
        shell%program = 'cmd'
        call shell%arguments%push('/c')
        call shell%arguments%push('echo it')
        call program_run(shell, result, st, output=output)
        call test_assert_equal_str(suite, 'it' // new_line('a'), plain(output), 'the system''s own shell')
    end subroutine test_arguments

    subroutine test_environment()
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: output
        type(string_list_t) :: list
        integer :: before
        call environment_copy(list)
        before = list%n
        call test_assert(suite, before > 0, 'copy of the environment')
        call environment_set(list, 'FORTSTD_TEST', 'a')
        call environment_set(list, 'FORTSTD_TEST', 'x = y')
        call test_assert_equal_int(suite, before + 1, list%n, 'a variable is replaced')
        job = self_as('variable', 'FORTSTD_TEST')
        call program_run(job, result, st, output=output)
        call test_assert_equal_str(suite, '1', output(1:min(1, len(output))), 'the variable is not in our own environment')
        job%environment = list
        call program_run(job, result, st, output=output)
        call test_assert_equal_str(suite, '0 x = y' // new_line('a'), plain(output), 'environment of the job', message(st))
        call environment_set(job%environment, 'PATH')
        job%arguments%items(3)%s = 'PATH'
        call program_run(job, result, st, output=output)
        call test_assert_equal_str(suite, '1', output(1:min(1, len(output))), 'only what the job gives')
    end subroutine test_environment

    subroutine test_folder()
        type(job_t) :: job
        type(program_result_t) :: result
        job = self_as('here')
        call folder_open(job%folder, base, st)
        call program_run(job, result, st)
        call test_assert(suite, st%ok() .and. file_exists(base // '/made here'), 'working folder', message(st))
        call folder_close(job%folder, st)
    end subroutine test_folder

    subroutine test_files()
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: text
        character, parameter :: LF = new_line('a')
        integer :: k
        call file_write_all(base // '/in', 'abc' // LF, st)
        job = self_as('echo')
        job%input%kind = STREAM_FILE
        job%output = stream_t(STREAM_FILE, append=.true.)
        job%error%kind = STREAM_OUTPUT
        call file_open(job%input%file, base // '/in', OPEN_READ, st)
        call file_open(job%output%file, base // '/log', OPEN_WRITE, st, CREATE_OR_EMPTY)
        do k = 1, 2
            call program_run(job, result, st)
            call test_assert(suite, st%ok(), 'streams from files', message(st))
        end do
        call file_close(job%input%file, st)
        call file_close(job%output%file, st)
        call file_read_all(base // '/log', text, st)
        call test_assert_equal_str(suite, repeat('got abc' // LF // 'done' // LF, 2), plain(text), &
            'both outputs at the end of one file')
        job = self_as('echo')
        call program_run(job, result, st, output=text)
        call test_assert_equal_str(suite, '', text, 'no input is an empty one')
    end subroutine test_files

    subroutine test_common_log()
        !! The caller adds a line between two lines of the program.
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_result_t) :: result
        character(len=:), allocatable :: text
        character, parameter :: LF = new_line('a')
        character(*), parameter :: ADDED = 'a longer line of the caller' // LF
        type(file_t) :: own
        integer :: k
        call file_write_all(base // '/common', 'before' // LF, st)
        job = self_as('echo')
        job%input%kind = STREAM_PIPE
        job%output = stream_t(STREAM_FILE, append=.true.)
        job%error%kind = STREAM_NOTHING
        call file_open(job%output%file, base // '/common', OPEN_WRITE, st)
        call queue_open(queue, st)
        call program_start(run, job, st)
        call test_assert(suite, st%ok(), 'a common log', message(st))
        call queue_write(queue, run%input, '1' // LF, 1, st)
        call queue_wait(queue, event, st, 20 * SECOND)
        do k = 1, 1000
            call file_read_all(base // '/common', text, st)
            if (index(text, 'got 1') > 0) exit
            call time_sleep(SECOND / 100)
        end do
        call file_open(own, base // '/common', OPEN_WRITE, st)
        call file_write_at(own, len(text, int64), ADDED, len(ADDED, int64), st)
        call test_assert(suite, st%ok(), 'the line of the caller', message(st))
        call file_close(own, st)
        call queue_write(queue, run%input, '2' // LF, 1, st)
        call queue_wait(queue, event, st, 20 * SECOND)
        call pipe_close(run%input, st)
        call program_result(run, result, st, wait=.true.)
        call queue_close(queue, st)
        call program_close(run, st)
        call file_close(job%output%file, st)
        call file_read_all(base // '/common', text, st)
        call test_assert_equal_str(suite, 'before' // LF // 'got 1' // LF // ADDED // &
            'got 2' // LF, plain(text), 'nobody writes over the other')
    end subroutine test_common_log

#ifdef FORTSTD_LINUX
    subroutine test_adopted()
        !! Descendants of a program become children of a caller that wants that.
        integer(c_int), parameter :: ADOPT = 36, NO_WAIT = 1
        type(program_result_t) :: result
        integer(c_int) :: rc, status
        integer(int64) :: before
        type(file_t) :: lock
        character(len=:), allocatable :: name
        rc = c_prctl(ADOPT, 1_c_long, 0_c_long, 0_c_long, 0_c_long)
        call test_assert(suite, rc == 0, 'adopt orphans')
        before = time_steady()
        call program_run(self_as('parent', base // '/adopted', 'ends'), result, st)
        call test_assert(suite, st%ok() .and. result%exit_code == 0, 'a program with an orphan', message(st))
        call test_assert(suite, time_steady() - before < SECOND * 9 / 10, 'nothing waits for it')
        call test_assert(suite, c_waitpid(-1_c_int, status, NO_WAIT) <= 0, 'it is collected')
        ! Nobody asks for the result of its program, which ended with it.
        name = base // '/lock of a dead'
        call program_run(self_as('crash with lock', name, base // '/adopted too'), result, st, limit=20 * SECOND)
        call test_assert(suite, result%exit_code /= 0 .and. .not. result%timed_out, 'a program with a lock crashes', message(st))
        call file_open(lock, name, OPEN_READ_WRITE, st)
        before = time_steady()
        do
            call file_lock(lock, st, wait=.false.)
            if (st%ok() .or. time_steady() - before > 5 * SECOND) exit
            call time_sleep(SECOND / 1000)
        end do
        call test_assert(suite, st%ok(), 'an ended process does not hold it', message(st))
        call file_close(lock, st)
        do while (c_waitpid(-1_c_int, status, NO_WAIT) > 0)
        end do
        rc = c_prctl(ADOPT, 0_c_long, 0_c_long, 0_c_long, 0_c_long)
    end subroutine test_adopted
#endif

    subroutine test_large()
        type(program_result_t) :: result
        character(len=:), allocatable :: output, error
        call program_run(self_as('much'), result, st, output=output, error=error)
        output = plain(output)
        error = plain(error)
        call test_assert(suite, len(output) == 40000 * 40 .and. len(error) == 40000 * 21, 'nothing is lost')
        call test_assert_equal_str(suite, '00040000' // new_line('a'), output(max(1, len(output) - 8):), 'in order')
        call program_run(self_as('echo'), result, st, repeat('abcdefg' // new_line('a'), 100000), output)
        call test_assert_equal_int(suite, 100000 * 12, len(plain(output)), 'much input against much output')
    end subroutine test_large

    subroutine test_unread_input()
        type(program_result_t) :: result
        call program_run(self_as('exit', '3'), result, st, repeat('x', 1000000))
        call test_assert(suite, st%ok() .and. result%exit_code == 3, 'a program need not read its input', message(st))
    end subroutine test_unread_input

    subroutine test_limit()
        type(program_result_t) :: result
        integer(int64) :: before, passed
        before = time_steady()
        call program_run(self_as('sleep', '60000'), result, st, limit=SECOND / 5)
        passed = time_steady() - before
        call test_assert(suite, st%ok() .and. result%timed_out .and. result%stopped, 'limit of time', message(st))
        call test_assert(suite, passed >= SECOND / 5 .and. passed < 20 * SECOND, 'stopped at the limit')
        call program_run(self_as('sleep', '100'), result, st, limit=30 * SECOND)
        call test_assert(suite, .not. (result%timed_out .or. result%stopped), 'faster than the limit')
    end subroutine test_limit

    logical function ticks(name)
        !! Whether the ticker still writes.
        character(*), intent(in) :: name
        character(len=:), allocatable :: before, after
        call file_read_all(name, before, st)
        call time_sleep(SECOND / 4)
        call file_read_all(name, after, st)
        ticks = before /= after
    end function ticks

    subroutine test_descendants()
        type(program_result_t) :: result
        type(program_t) :: run
        type(job_t) :: job
        type(status_t) :: other
        character(len=:), allocatable :: output, name
        integer(int64) :: before
        name = base // '/ends'
        before = time_steady()
        call program_run(self_as('parent', name, 'ends'), result, st, output=output)
        call test_assert_equal_str(suite, 'ready' // new_line('a'), plain(output), 'a program with a descendant')
        call test_assert(suite, time_steady() - before < 20 * SECOND, 'its descendant does not hold us')
        call test_assert(suite, file_exists(name) .and. .not. ticks(name), 'the descendant ended with the program')
        name = base // '/grouped'
        job = self_as('leader', name)
        job%output%kind = STREAM_NOTHING
        call program_run(job, result, st)
        call test_assert(suite, st%ok() .and. result%exit_code == 0, 'a program with a group of its own', message(st))
        call test_assert(suite, file_exists(name) .and. .not. ticks(name), 'it ended with the program')
        name = base // '/stays'
        job = self_as('parent', name, 'stays')
        job%output%kind = STREAM_NOTHING
        call program_start(run, job, st)
        do while (.not. file_exists(name) .and. time_steady() - before < 40 * SECOND)
            call time_sleep(SECOND / 100)
        end do
        call test_assert(suite, ticks(name), 'the descendant runs')
        call program_stop(run, st)
        call test_assert(suite, st%ok(), 'stop', message(st))
        call program_result(run, result, st, wait=.true.)
        call test_assert(suite, st%ok() .and. result%stopped, 'result of a stopped program', message(st))
        call test_assert(suite, .not. ticks(name), 'the descendant is stopped too')
        call program_stop(run, st)
        call test_assert(suite, st%ok(), 'stop an ended program', message(st))
        call program_close(run, other)
        name = base // '/left'
        job = self_as('parent', name, 'stays')
        job%output%kind = STREAM_NOTHING
        call program_start(run, job, st)
        do while (.not. file_exists(name) .and. time_steady() - before < 60 * SECOND)
            call time_sleep(SECOND / 100)
        end do
        call program_close(run, st)
        call test_assert(suite, st%ok() .and. .not. ticks(name), 'close stops everything', message(st))
    end subroutine test_descendants

    subroutine test_ended_caller()
        !! Its program and the program of that, in a session of its own, still
        !! hold the output, so the run would reach its limit.
        type(program_result_t) :: result
        character(len=:), allocatable :: output, error, near, far
        near = base // '/near'
        far = base // '/far'
        call program_run(self_as('crash', near, far), result, st, output=output, error=error, limit=20 * SECOND)
        call test_assert(suite, index(plain(output), 'ready' // new_line('a')) == 1, 'a program that crashes')
        call test_assert(suite, .not. result%timed_out .and. result%exit_code /= 0, 'nobody holds its output')
        call test_assert(suite, file_exists(near) .and. .not. ticks(near), 'its program ended with it')
        call test_assert(suite, file_exists(far) .and. .not. ticks(far), 'and the program of that')
    end subroutine test_ended_caller

    subroutine test_hold()
        !! A lock that is held lasts longer than the file of the caller.
        type(file_t) :: mine, again, other
        type(program_t) :: run
        type(status_t) :: ending
        type(program_result_t) :: dead
        character(len=:), allocatable :: name
        name = base // '/lock'
        call file_open(mine, name, OPEN_READ_WRITE, st, CREATE_IF_MISSING)
        call file_lock(mine, st, wait=.false.)
        call test_assert(suite, st%ok(), 'a lock', message(st))
        call program_hold(mine, st)
        call test_assert(suite, st%ok(), 'hold it', message(st))
        call file_open(other, name, OPEN_READ_WRITE, st)
        if (system_name() /= 'windows') then
            again = mine
            call file_close(mine, st)
            call time_sleep(SECOND / 5)
            call file_lock(other, st, wait=.false.)
            call test_assert_equal_int(suite, STD_ERR_BUSY, st%code, 'it lasts after closing')
            ! a program that starts now is known to the one that holds the lock
            call program_start(run, self_as('ticker', base // '/held'), st)
            call program_let_go(again, st)
            call test_assert(suite, st%ok(), 'let it go', message(st))
            call file_lock(other, st)
            call test_assert(suite, st%ok(), 'the lock is free', message(st))
            call program_close(run, ending)
            call test_assert(suite, .not. ticks(base // '/held'), 'a program of that time')
        end if
        call file_close(mine, st)
        call file_close(other, st)
        ! from now on the programs of before must still be known
        name = base // '/crash lock'
        call program_start(run, self_as('crash with lock', name, base // '/locked'), st)
        call program_result(run, dead, st, wait=.true.)
        call test_assert(suite, st%ok() .and. dead%exit_code /= 0, 'a program with a lock crashes', message(st))
        call file_open(other, name, OPEN_READ_WRITE, st)
        call file_lock(other, st)
        call test_assert(suite, st%ok(), 'its lock is free later', message(st))
        call test_assert(suite, file_exists(base // '/locked') .and. .not. ticks(base // '/locked'), 'and its program gone')
        call file_close(other, st)
        call program_close(run, ending)
        if (system_name() == 'windows') return
        ! its program has started another in a session of its own
        name = base // '/large'
        call program_start(run, self_as('crash with lock', name // ' crash', name, 'stays'), st)
        call program_result(run, dead, st, wait=.true.)
        call file_open(other, name // ' crash', OPEN_READ_WRITE, st)
        call file_lock(other, st)
        call file_open(mine, name // '.lock', OPEN_READ_WRITE, st)
        call file_lock(mine, st, wait=.false.)
        call test_assert(suite, st%ok(), 'its lock is free only after every descendant ended', message(st))
        call file_close(mine, st)
        call file_close(other, st)
        call program_close(run, ending)
    end subroutine test_hold

    subroutine test_replace()
        type(program_result_t) :: result
        character(len=:), allocatable :: output, before, after, name
        character, parameter :: LF = new_line('a')
        integer :: k
        name = base // '/replaced'
        call program_run(self_as('replace', name), result, st, output=output, limit=20 * SECOND)
        output = plain(output)
        k = index(output, LF)
        before = output(:max(0, k - 1))
        after = output(k + 1:)
        if (system_name() == 'windows') then
            write (name, '(i0)') STD_ERR_UNSUPPORTED
            call test_assert_equal_str(suite, trim(name) // LF, after, 'a program cannot be replaced')
            return
        end if
        call test_assert(suite, len(before) > 0 .and. result%exit_code == 0, 'a program is replaced')
        call test_assert_equal_str(suite, before // ' as ' // UMLAUT // ' yes' // LF, after, 'and keeps its number')
        call test_assert(suite, file_exists(name) .and. .not. ticks(name), 'what it started has ended')
    end subroutine test_replace

    subroutine test_caught_stop()
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_result_t) :: result
        character(len=:), allocatable :: identity, own
        if (system_name() == 'windows') return
        job = self_as('until asked')
        job%output%kind = STREAM_PIPE
        call program_start(run, job, st)
        call process_identity(int(run%handle), identity, st)
        call process_identity(system_process_id(), own, st)
        call test_assert(suite, len(identity) > 0 .and. identity /= own, 'two programs, two identities')
        call queue_open(queue, st)
        call queue_read(queue, run%output, 1, st)
        call queue_wait(queue, event, st, 20 * SECOND)
        call test_assert_equal_str(suite, 'T' // new_line('a'), event%text, 'requests are caught')
        call program_stop(run, st, politely=.true.)
        call queue_wait(queue, event, st, 20 * SECOND)
        call test_assert_equal_str(suite, 'asked' // new_line('a'), event%text, 'the first request is told')
        call program_stop(run, st, politely=.true.)
        call queue_wait(queue, event, st, 20 * SECOND)
        call test_assert(suite, event%kind == EVENT_CLOSED, 'the second one ends the program')
        call queue_close(queue, st)
        call program_result(run, result, st, wait=.true.)
        call process_identity(int(run%handle), identity, st)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'an ended program has no identity')
        call program_close(run, st)
    end subroutine test_caught_stop

    subroutine test_exchanged()
        !! A program whose name leads to another file by now finds its own file
        !! or says that it cannot.
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: path, output
        if (system_name() == 'windows') return
        call program_own(path, st)
        call file_copy(path, base // '/exchanged', st)
        job = self_as('exchanged')
        job%program = base // '/exchanged'
        call program_run(job, result, st, output=output)
        if (system_name() == 'linux') then
            call test_assert_equal_str(suite, '0' // new_line('a') // 'T T' // new_line('a'), output, &
                'an exchanged program finds its file')
        else
            call test_assert_equal_str(suite, '3' // new_line('a'), output, 'an exchanged program is told')
        end if
    end subroutine test_exchanged

    subroutine test_usage()
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_usage_t) :: usage, again
        type(program_result_t) :: result
        type(status_t) :: other
        character(len=:), allocatable :: heard, name
        call program_usage(run, usage, st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'usage of nothing')
        name = self // '.written'
        job = self_as('hold', name)
        job%input%kind = STREAM_PIPE
        job%output%kind = STREAM_PIPE
        call queue_open(queue, st)
        call program_start(run, job, st)
        call queue_read(queue, run%output, 1, st)
        heard = ''
        do while (index(heard, 'ready') == 0)
            call queue_wait(queue, event, st, 30 * SECOND)
            if (.not. st%ok() .or. event%kind /= EVENT_DATA) exit
            heard = heard // event%text
        end do
        call test_assert_equal_str(suite, 'ready T ', in_one_line(plain(heard)), 'a program that uses something')
        call program_usage(run, usage, st)
        call test_assert(suite, st%ok(), 'usage', message(st))
        call test_assert(suite, usage%user_time > SECOND / 5 .and. usage%user_time < 20 * SECOND, 'its time')
        call test_assert(suite, usage%peak_memory > 80 * MIB .and. usage%peak_memory < 400 * MIB, 'its memory')
        if (.not. in_memory(name)) &
            call test_assert(suite, usage%written >= 4 * MIB .and. usage%written < 100 * MIB, 'what it wrote')
        call test_assert_equal_int(suite, 0, usage%blocked, 'nothing blocks it')
        call pipe_close(run%input, st)
        call program_result(run, result, st, wait=.true.)
        call test_assert(suite, st%ok() .and. result%peak_memory >= usage%peak_memory, 'memory of the result', message(st))
        call program_usage(run, again, st)
        call test_assert(suite, st%ok() .and. again%user_time == usage%user_time, 'the last answer stays')
        call queue_close(queue, other)
        call program_close(run, other)
        call file_remove(name, other)
    end subroutine test_usage

    logical function in_memory(name)
        !! Whether Linux counts nothing for this program either.
        character(*), intent(in) :: name
        character(len=:), allocatable :: before, after
        in_memory = .false.
        if (system_name() /= 'linux') return
        call file_read_all('/proc/self/io', before, st)
        call file_write_all(name, repeat('x', int(4 * MIB)), st)
        call file_read_all('/proc/self/io', after, st)
        before = before(index(before, new_line('a') // 'write_bytes'):)
        after = after(index(after, new_line('a') // 'write_bytes'):)
        in_memory = before == after
    end function in_memory

    subroutine test_dialogue()
        !! A program that answers line by line, as a language server does.
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_result_t) :: result
        type(status_t) :: other
        character(len=:), allocatable :: heard
        character(len=1) :: digit
        integer :: k
        job = self_as('echo')
        job%input%kind = STREAM_PIPE
        job%output%kind = STREAM_PIPE
        job%error%kind = STREAM_NOTHING
        call queue_open(queue, st)
        call program_start(run, job, st)
        call test_assert(suite, st%ok(), 'start', message(st))
        call program_result(run, result, st)
        call test_assert_equal_int(suite, STD_ERR_BUSY, st%code, 'no result of a running program')
        call queue_read(queue, run%output, 7, st)
        heard = ''
        do k = 1, 3
            write (digit, '(i1)') k
            call queue_write(queue, run%input, digit // new_line('a'), 8, st)
            do while (index(heard, 'got ' // digit) == 0)
                call queue_wait(queue, event, st, 20 * SECOND)
                if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
                if (event%kind == EVENT_DATA .and. event%tag == 7) heard = heard // event%text
            end do
        end do
        call test_assert_equal_str(suite, 'got 1 got 2 got 3 ', in_one_line(plain(heard)), 'answers')
        call queue_wait(queue, event, st, SECOND / 50)
        do while (event%kind == EVENT_WRITTEN)
            call queue_wait(queue, event, st, SECOND / 50)
        end do
        call test_assert(suite, st%ok() .and. event%kind == EVENT_NONE, 'nothing happens', message(st))
        call queue_program(queue, run, 9, st)
        call pipe_close(run%input, st)
        call test_assert(suite, st%ok(), 'close its input', message(st))
        k = 0
        do while (k /= 3)
            call queue_wait(queue, event, st, 20 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) exit
            if (event%kind == EVENT_CLOSED .and. event%tag == 7) k = k + 1
            if (event%kind == EVENT_ENDED .and. event%tag == 9) k = k + 2
        end do
        call test_assert_equal_int(suite, 3, k, 'end of the output and of the program')
        call program_result(run, result, st)
        call test_assert(suite, st%ok() .and. result%exit_code == 0, 'its result', message(st))
        call queue_close(queue, st)
        call program_close(run, other)
        call test_assert(suite, st%ok() .and. other%ok(), 'close')
    end subroutine test_dialogue

    subroutine test_own_input()
        !! A program that waits for its input for a limited time.
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(program_result_t) :: result
        type(status_t) :: other
        character(len=:), allocatable :: heard, rest
        job = self_as('listen')
        job%input%kind = STREAM_PIPE
        job%output%kind = STREAM_PIPE
        call queue_open(queue, st)
        call program_start(run, job, st)
        call test_assert(suite, st%ok(), 'start', message(st))
        call queue_read(queue, run%output, 7, st)
        heard = ''
        call hear(queue, heard, 'silence')
        ! without the end of a line, and bytes that a text stream would change
        call queue_write(queue, run%input, 'a' // char(13) // char(10) // char(0) // char(26) // char(200), 8, st)
        call hear(queue, heard, 'heard')
        call test_assert(suite, index(plain(heard), 'silence T' // new_line('a')) == 1, 'no input within the limit', heard)
        call test_assert(suite, index(heard, 'silence F') == 0, 'the limit is not shorter', heard)
        call pipe_close(run%input, st)
        call hear(queue, heard, 'end')
        rest = in_one_line(plain(heard(index(heard, 'heard'):)))
        call test_assert_equal_str(suite, 'heard 97 13 10 0 26 200 ', rest(:min(24, len(rest))), 'all bytes at once')
        call test_assert(suite, index(rest, 'end 0 0 ') > 0, 'end of the input', rest)
        call program_result(run, result, st)
        call queue_close(queue, st)
        call program_close(run, other)
    end subroutine test_own_input

    subroutine test_endless_limit()
        !! The largest limit is no limit, for the one that reads and for the one
        !! that waits.
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: other
        job = self_as('listen', 'endless')
        job%input%kind = STREAM_PIPE
        job%output%kind = STREAM_PIPE
        call queue_open(queue, st)
        call program_start(run, job, st)
        call queue_read(queue, run%output, 7, st)
        call queue_wait(queue, event, st, SECOND / 2)
        call test_assert_equal_int(suite, EVENT_NONE, event%kind, 'reading waits')
        call pipe_close(run%input, st)
        call queue_wait(queue, event, st, huge(SECOND))
        call test_assert(suite, st%ok() .and. event%kind == EVENT_DATA, 'waiting waits', message(st))
        call queue_close(queue, st)
        call program_close(run, other)
    end subroutine test_endless_limit

    subroutine hear(queue, heard, awaited)
        !! Adds output until a line starts with `awaited` and ends.
        type(queue_t), intent(inout) :: queue
        character(len=:), allocatable, intent(inout) :: heard
        character(*), intent(in) :: awaited
        type(event_t) :: event
        integer :: at
        do
            at = index(heard, awaited)
            if (at > 0) then
                if (index(heard(at:), new_line('a')) > 0) return
            end if
            call queue_wait(queue, event, st, 20 * SECOND)
            if (.not. st%ok() .or. event%kind == EVENT_NONE) return
            if (event%kind == EVENT_DATA) heard = heard // event%text
        end do
    end subroutine hear

    function in_one_line(text) result(line)
        character(*), intent(in) :: text
        character(len=:), allocatable :: line
        integer :: k
        line = text
        do k = 1, len(line)
            if (line(k:k) == new_line('a')) line(k:k) = ' '
        end do
    end function in_one_line

    subroutine test_several()
        !! More programs than the queue has room for at first.
        integer, parameter :: MANY = 12
        type(program_t) :: runs(MANY)
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_result_t) :: result
        type(status_t) :: other
        character(len=8) :: time
        integer :: k, order(MANY)
        integer(int64) :: before
        call queue_open(queue, st)
        before = time_steady()
        do k = 1, MANY
            write (time, '(i0)') merge(1500, 300, k == 5)
            call program_start(runs(k), self_as('sleep', trim(time)), st)
            if (st%ok()) call queue_program(queue, runs(k), k, st)
            if (.not. st%ok()) exit
        end do
        call test_assert(suite, st%ok(), 'start several', message(st))
        order = 0
        do k = 1, MANY
            call queue_wait(queue, event, st, 30 * SECOND)
            if (event%kind /= EVENT_ENDED) exit
            order(k) = event%tag
            call program_result(runs(event%tag), result, st)
            if (.not. st%ok()) exit
        end do
        call test_assert(suite, st%ok(), 'results of several', message(st))
        call test_assert_equal_int(suite, MANY * (MANY + 1) / 2, sum(order), 'every end arrives once')
        call test_assert_equal_int(suite, 5, order(MANY), 'the slowest last')
        call test_assert(suite, time_steady() - before < 5 * SECOND, 'at the same time')
        do k = 1, MANY
            call program_close(runs(k), other)
        end do
        ! a program that ended before the queue knew it
        call program_start(runs(1), self_as('exit', '3'), st)
        call time_sleep(SECOND / 2)
        call queue_program(queue, runs(1), 1, st)
        call queue_wait(queue, event, st, 20 * SECOND)
        call test_assert_equal_int(suite, EVENT_ENDED, event%kind, 'an end in the past')
        call program_close(runs(1), other)
        ! forget a source
        call program_start(runs(2), self_as('sleep', '100'), st)
        call queue_program(queue, runs(2), 2, st)
        call queue_remove(queue, 2)
        call queue_wait(queue, event, st, SECOND / 2)
        call test_assert_equal_int(suite, EVENT_NONE, event%kind, 'a removed source is silent')
        call program_close(runs(2), other)
        call queue_close(queue, st)
    end subroutine test_several

    subroutine test_wake()
        type(queue_t) :: queue
        type(event_t) :: event
        integer(int64) :: before
        call queue_open(queue, st)
        call queue_wake(queue, st)
        call queue_wait(queue, event, st, 20 * SECOND)
        call test_assert(suite, st%ok() .and. event%kind == EVENT_WOKEN, 'wake', message(st))
        before = time_steady()
        call queue_wait(queue, event, st, SECOND / 10)
        call test_assert(suite, event%kind == EVENT_NONE .and. time_steady() - before >= SECOND / 11, 'limit of waiting')
        call queue_close(queue, st)
        call queue_wait(queue, event, st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'wait at a closed queue')
    end subroutine test_wake

    subroutine test_errors()
        type(program_t) :: run
        type(program_result_t) :: result
        type(job_t) :: job
        job%program = 'fortstd-has-no-such-program'
        call program_start(run, job, st)
        call test_assert_equal_int(suite, STD_ERR_NOT_FOUND, st%code, 'missing program')
        call program_result(run, result, st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'result of nothing')
        job = self_as('exit', 'a' // c_null_char)
        call program_start(run, job, st)
        call test_assert_equal_int(suite, STD_ERR_ARGUMENT, st%code, 'NUL in an argument')
        call file_write_all(base // '/broken.exe', 'no program', st, permissions=int(o'755'))
        job = self_as('exit', '3')
        job%program = base // '/broken.exe'
        call program_start(run, job, st)
        call test_assert(suite, .not. st%ok(), 'a file that is no program')
        call program_close(run, st)
        call test_assert(suite, st%ok(), 'close a program that did not start', message(st))
    end subroutine test_errors

end program test_program
