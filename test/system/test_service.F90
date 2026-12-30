module service_cases
    !! The test installs itself as a service of the user, on Windows of the
    !! computer, and removes it again. Where that is not possible, as in a
    !! container, only the entries are checked.
    use iso_fortran_env, only: int64
    use fortstd_program, only: job_t, program_result_t, program_run, program_arguments
    use fortstd_service
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, test_assert
    implicit none

    character(*), parameter :: LF = new_line('a')
    integer(int64), parameter :: SECOND = 1000000000_int64
    type(test_suite_t) :: suite
    type(status_t) :: status

contains

    subroutine serve(folder, name)
        !! Fails at its first start and runs at the second.
        character(*), intent(in) :: folder, name
        logical :: is_service
        call service_begin(name, status, is_service)
        if (.not. file_exists(folder // '/first')) then
            call file_write_all(folder // '/first', 'x', status)
            call service_ready('fails soon')
            call time_sleep(SECOND / 2)
            call service_end(3)
            stop 3
        end if
        call file_write_all(folder // '/start', trim(merge('service', 'no     ', is_service)), status)
        call time_sleep(SECOND / 2)
        call service_ready('ready')
        call file_write_all(folder // '/ready', 'x', status)
        do while (.not. system_stop_requested())
            call time_sleep(SECOND / 50)
        end do
        call file_write_all(folder // '/clean', 'x', status)
        call service_end()
    end subroutine serve

    subroutine entries()
        type(service_t) :: service
        character(len=:), allocatable :: text
        integer :: state
        service%name = 'example'
        service%title = '100 % <example> & more'
        service%program = '/opt/my programs/example'
        call service%arguments%push('a "word" \ $HOME %h')
        call service%arguments%push('')
        call systemd_unit(service, text)
        ! systemd.service(5), COMMAND LINES, and systemd.unit(5), SPECIFIERS
        call check(index(text, LF // 'ExecStart="/opt/my programs/example" "a \"word\" \\ $$HOME %%h" ""' // LF) > 0, &
            'arguments reach the program unchanged')
        call check(index(text, LF // 'Description=100 %% <example> & more' // LF) > 0, 'so does the title')
        call check(index(text, LF // 'WantedBy=default.target' // LF) > 0, 'a service of the user')
        service%for_computer = .true.
        service%user = 'somebody'
        call systemd_unit(service, text)
        call check(index(text, LF // 'WantedBy=multi-user.target' // LF) > 0, 'a service of the computer')
        call check(index(text, LF // 'User=somebody' // LF) > 0, 'under its user')
        service%arguments = string_list_t()
        call service%arguments%push('a\\b\"c d\')
        call command_line(service, .true., text)
        ! the rules of CommandLineToArgvW
        call check(text == '"/opt/my programs/example" "a\\b\\\"c d\\"', 'arguments for Windows')
        call service%arguments%push('<&>')
        call launchd_list(service, text)
        call check(index(text, '<string>&lt;&amp;&gt;</string>') > 0, 'signs of XML are written as such')
        call read_back()
        service%name = '../passwd'
        call service_state(service, state, status)
        call check(status%code == STD_ERR_ARGUMENT, 'a path is no name')
    end subroutine entries

    subroutine read_back()
        !! What is written for each system is read as it was.
        type(service_t) :: service, back
        character(len=:), allocatable :: text
        integer :: kind, i
        service%name = 'example'
        service%program = '/opt/my programs/example'
        service%folder = '/var/100 % <a> & b'
        call service%arguments%push('a "word" \ $HOME %h $$ %%')
        call service%arguments%push('')
        call service%arguments%push('ends with \')
        call service%arguments%push('\\server\\"x"\\')
        call service%arguments%push('<&> &amp; a' // LF // 'b')
        do kind = 1, 3
            back = service_t()
            if (kind == 1) call systemd_unit(service, text)
            if (kind == 1) call read_systemd_unit(text, back)
            if (kind == 2) call launchd_list(service, text)
            if (kind == 2) call read_launchd_list(text, back)
            if (kind == 3) call command_line(service, .true., text)
            if (kind == 3) call read_command_line(text, .true., back)
            call check(back%program == service%program .and. back%arguments%n == service%arguments%n, 'its program is read')
            do i = 1, min(back%arguments%n, service%arguments%n)
                call check(back%arguments%items(i)%s == service%arguments%items(i)%s, &
                    'and its argument: ' // back%arguments%items(i)%s)
            end do
            if (kind < 3) call check(back%folder == service%folder, 'and its folder')
        end do
        back = service_t()
        call read_launchd_list('nothing of this kind', back)
        call check(.not. allocated(back%program) .and. back%arguments%n == 0, 'a file of somebody else')
    end subroutine read_back

    subroutine whole_life()
        type(service_t) :: service, installed
        character(len=:), allocatable :: folder, name, text
        integer :: state
        if (.not. can_install()) then
            print '(a)', 'no services here, only their entries were checked'
            return
        end if
        call random_name(name, status)
        service%name = 'fortstd-test-' // name
        service%for_computer = system_name() == 'windows'
        service%without_login = .false.
        service%pause = 1
        call folder_create_temporary('fortstd service-', folder, status)
        ! Wine does not start a service again
        if (system_name() == 'windows') call file_write_all(folder // '/first', 'x', status)
        call service%arguments%push('serve')
        call service%arguments%push(folder)
        call service%arguments%push(service%name)
        call service_state(service, state, status)
        call good('ask for the state')
        call check(state == SERVICE_MISSING, 'it is not there at first')
        call service_install(service, status)
        call good('install')
        installed%name = service%name
        installed%for_computer = service%for_computer
        call service_read(installed, status)
        call good('read what was installed')
        call check(installed%arguments%n == 3, 'with its arguments')
        if (installed%arguments%n == 3) call check(installed%arguments%items(2)%s == folder, 'as they were')
        call service_state(service, state, status)
        call check(state == SERVICE_STOPPED, 'installed and not started')
        call service_start(service, status)
        call good('start')
        call wait_for_file(folder // '/ready')
        call check(file_exists(folder // '/ready'), 'after a failure it is started again')
        call file_read_all(folder // '/start', text, status)
        call check(text == 'service', 'and knows that it is a service')
        call service_state(service, state, status)
        call check(state == SERVICE_RUNNING, 'it runs')
        call check(.not. file_exists(folder // '/clean'), 'and goes on')
        call service_stop(service, status)
        call good('stop')
        call check(file_exists(folder // '/clean'), 'it could end its work')
        call service_state(service, state, status)
        call check(state == SERVICE_STOPPED, 'it has stopped')
        call file_remove(folder // '/ready', status)
        call service_start(service, status)
        call good('start again')
        call wait_for_file(folder // '/ready')
        call check(file_exists(folder // '/ready'), 'starting waits until it is ready')
        call service_remove(service, status)
        call good('remove while it runs')
        call service_state(service, state, status)
        call check(state == SERVICE_MISSING, 'nothing is left')
        call folder_remove_tree(folder, status)
    end subroutine whole_life

    subroutine account_on_windows()
        type(service_t) :: service
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: name, output, complaint
        if (system_name() /= 'windows') return
        call random_name(name, status)
        service%name = 'fortstd-test-' // name
        service%for_computer = .true.
        service%user = 'NT AUTHORITY\LocalService'
        call service_install(service, status)
        call good('install for an account')
        job%program = 'reg'
        call job%arguments%push('query')
        call job%arguments%push('HKLM\SYSTEM\CurrentControlSet\Services\' // service%name)
        call job%arguments%push('/v')
        call job%arguments%push('ObjectName')
        call program_run(job, result, status, output=output, error=complaint, limit=20 * SECOND)
        call check(index(output, service%user) > 0, 'the service runs under this account')
        call service_remove(service, status)
        call good('and is removed')
    end subroutine account_on_windows

    subroutine wait_for_file(name)
        character(*), intent(in) :: name
        integer(int64) :: deadline
        deadline = time_steady() + 20 * SECOND
        do while (.not. file_exists(name) .and. time_steady() < deadline)
            call time_sleep(SECOND / 20)
        end do
    end subroutine wait_for_file

    logical function can_install()
        !! Whether there is a manager of services that listens to this user.
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: output, complaint
        character(len=20) :: user
        can_install = system_name() == 'windows'
        if (system_name() == 'macos') then              ! only while the user is logged in
            write (user, '(i0)') system_user_id()
            job%program = 'launchctl'
            call job%arguments%push('print')
            call job%arguments%push('gui/' // trim(user))
            call program_run(job, result, status, output=output, error=complaint, limit=10 * SECOND)
            can_install = status%ok() .and. result%exit_code == 0
        end if
        if (system_name() /= 'linux') return
        job%program = 'systemctl'
        call job%arguments%push('--user')
        call job%arguments%push('is-system-running')
        call program_run(job, result, status, output=output, error=complaint, limit=10 * SECOND)
        if (.not. status%ok()) return
        can_install = index(output, 'running') == 1 .or. index(output, 'degraded') == 1
    end function can_install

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

end module service_cases

program test_service
    use service_cases
    implicit none
    type(string_list_t) :: arguments
    call program_arguments(arguments)
    if (arguments%n == 3) then
        call serve(arguments%items(2)%s, arguments%items(3)%s)
        stop
    end if
    call test_suite_init(suite, 'service')
    call entries()
    call whole_life()
    call account_on_windows()
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_service
