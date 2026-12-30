program test_confine
    !! Programs with a root of their own. This program copies itself and its
    !! libraries into a folder and starts itself there.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64, error_unit, output_unit
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortstd_program
    use fortstd_network
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str, test_assert_equal_int
    implicit none

    interface
#ifndef FORTSTD_FORTOS
        subroutine c_abort() bind(C, name='abort')
        end subroutine c_abort
#endif
#ifdef FORTSTD_POSIX
        function c_geteuid() bind(C, name='geteuid') result(id)
            import :: c_int
            integer(c_int) :: id
        end function c_geteuid
#endif
    end interface

    integer(int64), parameter :: SECOND = 1000000000_int64, MIB = 1048576_int64
    character, parameter :: LF = new_line('a')
    type(test_suite_t) :: suite
    type(status_t) :: st
    type(string_list_t) :: arguments
    character(len=:), allocatable :: root

    call program_arguments(arguments)
    if (arguments%n > 0) then
        call act(arguments%items(1)%s)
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
        type(job_t) :: job

        call test_suite_init(suite, 'fortstd_confine')
        if (.not. system_can(CAN_CONFINE)) then
            print '(a)', 'This system gives no program a root of its own.'
            if (system_can(CAN_START_PROGRAMS)) then
                job = job_as('inside')
                job%root = '.'
                call expect_refusal(job, STD_ERR_UNSUPPORTED, 'root')
            end if
        else
            call folder_create_temporary('fortstd root ', root, st)
            call test_assert(suite, st%ok(), 'temporary folder', message(st))
            call fill_root()
            call test_inside()
            call test_ends()
            call test_descendants()
            call test_stop()
            call test_ended_caller()
            call test_usage()
            call test_many()
            call test_errors()
            call folder_remove_tree(root, st)
            call test_assert(suite, st%ok(), 'nobody uses the folder any more', message(st))
        end if
        call test_suite_summary(suite)
        call test_suite_exit(suite)
    end subroutine test

    ! the program inside

    subroutine act(what)
        character(len=*), intent(in) :: what
        type(connection_t) :: connection
        type(program_t) :: child
        type(job_t) :: job
        character(len=:), allocatable :: text
        character(len=100) :: line, name
        real, allocatable :: filled(:)
        real :: time
        integer :: k, port

        select case (what)
        case ('inside')
            call get_command_argument(0, name)
            print '(2a)', 'name ', trim(name)
#ifdef FORTSTD_POSIX
            print '(a,i0)', 'user ', c_geteuid()
#endif
            print '(a,l1)', 'few processes ', system_process_id() < 10
            print '(2a)', 'root', entries('/')
            print '(2a)', 'dev', entries('/dev')
            print '(a,l1)', 'outside ', file_exists(arguments%items(2)%s)
            call file_read_all('before', text, st)
            print '(2a)', 'read ', text
            call file_write_all('/work/made inside', 'new', st)
            print '(a,i0)', 'write ', st%code
            call file_write_all('/dev/made inside', 'new', st)
            print '(a,l1)', 'device ', st%ok()
            read (*, '(a)') line
            print '(2a)', 'input ', trim(line)
            read (arguments%items(3)%s, *) port
            call network_connect(connection, '127.0.0.1', port, st, 2 * SECOND)
            print '(a,l1)', 'network ', st%ok()
            flush (output_unit)
            write (error_unit, '(a)') 'and an error'
            flush (error_unit)
            stop 7, quiet=.true.
        case ('abort')
            call c_abort()
        case ('orphan', 'wait')
            job = job_as('ticker')
            job%program = '/bin/self'
            job%terminal = .true.
            job%leave_descendants = .true.
            call program_start(child, job, st)
            if (.not. st%ok()) error stop 'no child'
            do while (.not. file_exists('/work/ticks'))
                call time_sleep(SECOND / 100)
            end do
            print '(a)', 'ready'
            flush (output_unit)
            if (what == 'wait') call time_sleep(60 * SECOND)
        case ('ticker')
            do k = 1, 6000
                write (line, '(i0)') k
                call file_write_all('/work/ticks', trim(line), st)
                call time_sleep(SECOND / 100)
            end do
        case ('caller')
            ! outside, ends while its program runs
            root = arguments%items(2)%s
            job = inside_as('wait')
            job%output%kind = STREAM_SAME
            call program_start(child, job, st)
            do while (.not. file_exists(root // '/work/ticks'))
                call time_sleep(SECOND / 100)
            end do
            call c_abort()
        case ('hold')
            allocate (filled(int(80 * MIB / 4)))
            filled = 1.0
            do
                filled = filled + 1.0
                call cpu_time(time)
                if (time > 0.3) exit
            end do
            print '(a,l1)', 'ready ', filled(7) > 1.0
            flush (output_unit)
            read (*, '(a)', iostat=k) line
        end select
    end subroutine act

    function entries(folder) result(text)
        character(len=*), intent(in) :: folder
        character(len=:), allocatable :: text
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer :: k

        call folder_list(folder, names, kinds, st)
        call names%sort()
        text = ''
        do k = 1, names%n
            text = text // ' ' // names%items(k)%s
        end do
    end function entries

    ! helpers

    function message(status) result(text)
        type(status_t), intent(in) :: status
        character(len=:), allocatable :: text
        text = ''
        if (allocated(status%message)) text = status%message
    end function message

    function job_as(what, a, b) result(job)
        character(len=*), intent(in) :: what
        character(len=*), intent(in), optional :: a, b
        type(job_t) :: job
        call program_own(job%program, st)
        call job%arguments%push(what)
        if (present(a)) call job%arguments%push(a)
        if (present(b)) call job%arguments%push(b)
    end function job_as

    function inside_as(what, a, b) result(job)
        character(len=*), intent(in) :: what
        character(len=*), intent(in), optional :: a, b
        type(job_t) :: job
        job = job_as(what, a, b)
        job%program = 'bin/self'
        job%root = root
        job%root_folder = 'work'
        allocate (job%environment)
        call job%environment%push('LD_LIBRARY_PATH=/lib')
        job%output%kind = STREAM_PIPE
        job%error%kind = STREAM_PIPE
    end function inside_as

    subroutine fill_root()
        !! The libraries are those that Linux has mapped for this program. The
        !! first number of a version belongs to the name they are searched by.
        character(len=:), allocatable :: own, name, base
        character(len=4096) :: line
        integer :: unit, ios, first, last

        call folder_create(root // '/bin', st)
        call folder_create(root // '/lib', st)
        call folder_create(root // '/lib64', st)
        call folder_create(root // '/work', st)
        call program_own(own, st)
        call file_copy(own, root // '/bin/self', st)
        call test_assert(suite, st%ok(), 'copy of the program', message(st))
        call file_write_all(root // '/work/before', 'made before', st)
        open (newunit=unit, file='/proc/self/maps', status='old', action='read')
        do
            read (unit, '(a)', iostat=ios) line
            if (ios /= 0) exit
            first = index(line, '/')
            if (first == 0 .or. index(line, '.so') == 0) cycle
            name = trim(line(first:))
            base = name(index(name, '/', back=.true.) + 1:)
            last = index(base, '.so.')
            if (last > 0) then
                last = last + 4
                do while (last <= len(base))
                    if (base(last:last) == '.') exit
                    last = last + 1
                end do
                base = base(:last - 1)
            end if
            if (file_exists(root // '/lib/' // base)) cycle
            call file_copy(name, root // '/lib/' // base, st)
            if (index(base, 'ld-') == 1) call file_copy(name, root // '/lib64/' // base, st)
        end do
        close (unit)
    end subroutine fill_root

    ! tests

    subroutine test_inside()
        type(listener_t) :: listener
        type(program_result_t) :: result
        type(job_t) :: job
        character(len=:), allocatable :: output, error, own
        character(len=10) :: port

        call network_listen(listener, 0, st)
        write (port, '(i0)') listener%port
        call program_own(own, st)
        job = inside_as('inside', own, trim(port))
        job%name = 'as/told'
        call program_run(job, result, st, input='some text' // LF, output=output, error=error, limit=20 * SECOND)
        call test_assert(suite, st%ok(), 'run inside', message(st))
        call test_assert_equal_str(suite, &
            'name as/told' // LF // 'user 0' // LF // 'few processes T' // LF // &
            'root bin dev lib lib64 work' // LF // 'dev full null random urandom zero' // LF // &
            'outside F' // LF // 'read made before' // LF // 'write 0' // LF // 'device F' // LF // &
            'input some text' // LF // 'network F' // LF, output, 'what it sees')
        call test_assert_equal_str(suite, 'and an error' // LF, error, 'its errors')
        call test_assert_equal_int(suite, 7, result%exit_code, 'its exit code')
        call test_assert(suite, .not. result%stopped, 'it ended by itself')
        call file_read_all(root // '/work/made inside', output, st)
        call test_assert_equal_str(suite, 'new', output, 'its file is there')
        call test_assert(suite, .not. file_exists(root // '/dev/null'), 'the devices are seen only inside')
        call network_close(listener, st)
    end subroutine test_inside

    subroutine test_ends()
        type(program_result_t) :: result

        call program_run(inside_as('abort'), result, st, limit=20 * SECOND)
        call test_assert_equal_int(suite, 134, result%exit_code, 'abort')
        call test_assert(suite, result%stopped .and. .not. result%timed_out, 'abort is no exit code')
        call program_run(inside_as('none of these'), result, st, limit=20 * SECOND)
        call test_assert_equal_int(suite, 0, result%exit_code, 'usual end')
    end subroutine test_ends

    subroutine test_descendants()
        type(program_result_t) :: result

        call program_run(inside_as('orphan'), result, st, limit=20 * SECOND)
        call test_assert(suite, st%ok() .and. result%exit_code == 0, 'a program that leaves a child', message(st))
        call expect_silence('the child has ended too')
    end subroutine test_descendants

    subroutine test_stop()
        type(program_result_t) :: result
        integer(int64) :: before

        before = time_steady()
        call program_run(inside_as('wait'), result, st, limit=SECOND)
        call test_assert(suite, result%timed_out .and. result%stopped, 'limit of time')
        call test_assert(suite, time_steady() - before < 20 * SECOND, 'it is stopped at once')
        call expect_silence('all are stopped')
    end subroutine test_stop

    subroutine test_ended_caller()
        type(program_result_t) :: result
        type(job_t) :: job
        character(len=:), allocatable :: output

        job = job_as('caller', root)
        job%leave_descendants = .true.
        call program_run(job, result, st, output=output, limit=20 * SECOND)
        call test_assert_equal_int(suite, 134, result%exit_code, 'the caller has crashed')
        call expect_silence('its programs end with it')
    end subroutine test_ended_caller

    subroutine expect_silence(what)
        character(len=*), intent(in) :: what
        character(len=:), allocatable :: before, after

        call file_read_all(root // '/work/ticks', before, st)
        call test_assert(suite, st%ok(), what // ': it had run')
        call time_sleep(SECOND / 5)
        call file_read_all(root // '/work/ticks', after, st)
        call test_assert_equal_str(suite, before, after, what)
        call file_remove(root // '/work/ticks', st)
    end subroutine expect_silence

    subroutine test_usage()
        type(program_t) :: run
        type(program_usage_t) :: usage
        type(program_result_t) :: result
        type(queue_t) :: queue
        type(event_t) :: event
        type(job_t) :: job

        job = inside_as('hold')
        job%input%kind = STREAM_PIPE
        call program_start(run, job, st)
        call test_assert(suite, st%ok(), 'start', message(st))
        call queue_open(queue, st)
        call queue_read(queue, run%output, 1, st)
        call queue_wait(queue, event, st, 30 * SECOND)
        call test_assert(suite, event%kind == EVENT_DATA, 'it is ready')
        call program_usage(run, usage, st)
        call test_assert(suite, usage%cpu_time > SECOND / 5 .and. usage%cpu_time < 30 * SECOND, 'time so far')
        call test_assert(suite, usage%peak_memory > 80 * MIB .and. usage%peak_memory < 400 * MIB, 'memory so far')
        call test_assert(suite, usage%sent >= 8 .and. usage%sent < MIB, 'bytes so far')
        call pipe_close(run%input, st)
        call program_result(run, result, st, wait=.true.)
        call test_assert(suite, result%exit_code == 0 .and. .not. result%stopped, 'it ends with its input')
        call test_assert(suite, result%cpu_time > SECOND / 5, 'time in all')
        call test_assert(suite, result%peak_memory > 80 * MIB, 'memory in all')
        call queue_close(queue, st)
        call program_close(run, st)
    end subroutine test_usage

    subroutine test_many()
        !! At the same time, so that no program holds the pipe of another.
        integer, parameter :: N = 12
        type(program_t) :: runs(N)
        type(program_result_t) :: result
        type(job_t) :: job
        integer :: k, good

        do k = 1, N
            job = inside_as('hold')
            job%input%kind = STREAM_PIPE
            if (k > N / 2) job = inside_as('abort')
            job%output%kind = STREAM_NOTHING
            job%error%kind = STREAM_NOTHING
            call program_start(runs(k), job, st)
        end do
        good = 0
        do k = 1, N
            if (k <= N / 2) call pipe_close(runs(k)%input, st)
            call program_result(runs(k), result, st, wait=.true.)
            if (result%exit_code == merge(0, 134, k <= N / 2)) good = good + 1
            call program_close(runs(k), st)
        end do
        call test_assert_equal_int(suite, N, good, 'several at the same time')
    end subroutine test_many

    subroutine test_errors()
        type(job_t) :: job

        job = inside_as('inside')
        job%program = 'bin/missing'
        call expect_refusal(job, STD_ERR_NOT_FOUND, 'missing program')
        job = inside_as('inside')
        job%root = root // '/missing'
        call expect_refusal(job, STD_ERR_NOT_FOUND, 'missing root')
        job = inside_as('inside')
        job%root_folder = 'missing'
        call expect_refusal(job, STD_ERR_NOT_FOUND, 'missing working folder')
        job = inside_as('inside')
        job%terminal = .true.
        call expect_refusal(job, STD_ERR_ARGUMENT, 'terminal')
        job = inside_as('inside')
        job%root = ''
        call expect_refusal(job, STD_ERR_NOT_FOUND, 'empty root')
    end subroutine test_errors

    subroutine expect_refusal(job, code, what)
        type(job_t), intent(in) :: job
        integer, intent(in) :: code
        character(len=*), intent(in) :: what
        type(program_t) :: run
        type(status_t) :: other

        call program_start(run, job, st)
        call test_assert_equal_int(suite, code, st%code, what)
        call program_close(run, other)
    end subroutine expect_refusal

end program test_confine
