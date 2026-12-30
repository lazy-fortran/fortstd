module fortstd_service
    !! Programs that the system starts and watches: units of systemd on Linux,
    !! launchd on macOS, services on Windows.
    !!
    !! In the program itself:
    !!
    !!     call service_begin('example', status)
    !!     ... open what is needed ...
    !!     call service_ready('listens at port 8080')
    !!     do while (.not. system_stop_requested())
    !!     ...
    !!     call service_end()
    !!
    !! Started by hand, the same program runs in its terminal.
    use iso_fortran_env, only: int64
    use fortstd_host, only: report
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_service_entries
    use fortstd_service_types
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_exists, file_read_all, file_remove, file_write_all, folder_create, program_own, system_catch_stop, &
        system_user_id, time_sleep, time_steady
    ! As in fortstd_host, one of them has contents.
    use fortstd_service_posix
    use fortstd_service_windows
    use fortstd_service_none
    implicit none
    private

    public :: service_t, SERVICE_MISSING, SERVICE_STOPPED, SERVICE_RUNNING, SERVICE_CHANGING
    public :: service_begin, service_ready, service_tell, service_end
    public :: service_install, service_remove, service_start, service_stop, service_state, service_read
    public :: systemd_unit, launchd_list, command_line
    public :: read_systemd_unit, read_launchd_list, read_command_line

    character(*), parameter :: LF = new_line('a'), TAB = achar(9)
    integer, parameter :: LONGEST_START = 60
#ifdef FORTSTD_MACOS
    logical, parameter :: IS_MACOS = .true.
#else
    logical, parameter :: IS_MACOS = .false.
#endif

contains

    ! in the service

    subroutine service_begin(name, status, is_service)
        !! Before anything that takes long. From now on `system_stop_requested`
        !! tells when the system or a person wants the program to stop.
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        logical, intent(out), optional :: is_service
        logical :: by_system
        call report(status, host_service_begin(name, by_system), 'run as a service')
        if (present(is_service)) is_service = by_system
        if (status%ok()) call system_catch_stop(status)
    end subroutine service_begin

    subroutine service_ready(text)
        !! It does its work now. systemd starts what needs it, and
        !! `service_start` returns. `text` is shown by `systemctl status`.
        character(*), intent(in) :: text
        call host_service_tell(.true., text)
    end subroutine service_ready

    subroutine service_tell(text)
        !! What it does, also while it starts.
        character(*), intent(in) :: text
        call host_service_tell(.false., text)
    end subroutine service_tell

    subroutine service_end(code)
        !! The last call. The system starts the program again after a code that
        !! is not 0, so use it in `stop` too.
        integer, intent(in), optional :: code
        integer :: outcome
        outcome = 0
        if (present(code)) outcome = code
        call host_service_end(outcome)
    end subroutine service_end

    ! from outside

    subroutine service_install(service, status)
        !! Enters it, so that it starts with the computer, and replaces a
        !! former entry. `service_start` starts it now.
        type(service_t), intent(in) :: service
        type(status_t), intent(out) :: status
        type(service_t) :: whole
        character(len=:), allocatable :: text, file
        call complete(service, whole, status)
        if (.not. status%ok()) return
#ifdef FORTSTD_WINDOWS
        if (whole%for_computer) then
            call service_remove(whole, status)
            if (.not. status%ok()) return
            call command_line(whole, .true., text)
            call report(status, host_service_install(whole, text), 'install', whole%name)
        else
            status = status_fail(STD_ERR_UNSUPPORTED, 'install ' // whole%name // &
                ': services of Windows belong to the whole computer')
        end if
#else
        call entry_file(whole, file, status)
        if (.not. status%ok()) return
        if (IS_MACOS) then
            call launchd_list(whole, text)
        else
            call systemd_unit(whole, text)
        end if
        call folder_create(file(:index(file, '/', back=.true.) - 1), status, parents=.true.)
        if (status%ok()) call file_write_all(file, text, status, permissions=int(o'644'))
        if (.not. status%ok() .or. IS_MACOS) return
        call systemctl(whole, 'daemon-reload', status)
        if (status%ok()) call systemctl(whole, 'enable', status, whole%name // '.service')
        if (status%ok() .and. whole%without_login .and. .not. whole%for_computer) call stay_without_login(status)
#endif
    end subroutine service_install

    subroutine service_remove(service, status)
        !! Stops it first. Only `name` and `for_computer` count here and below.
        !! A service that is not there is no error.
        type(service_t), intent(in) :: service
        type(status_t), intent(out) :: status
        type(status_t) :: ignored
        character(len=:), allocatable :: file
        integer :: state
        call service_state(service, state, status)
        if (.not. status%ok() .or. state == SERVICE_MISSING) return
        call service_stop(service, ignored)
#ifdef FORTSTD_WINDOWS
        call report(status, host_service_remove(service%name), 'remove', service%name)
        associate (unused => file); end associate
#else
        call entry_file(service, file, status)
        if (.not. status%ok()) return
        if (.not. IS_MACOS) call systemctl(service, 'disable', ignored, service%name // '.service')
        call file_remove(file, status)
        if (.not. IS_MACOS) call systemctl(service, 'daemon-reload', ignored)
#endif
    end subroutine service_remove

    subroutine service_start(service, status)
        !! Returns when it has called `service_ready`, on macOS when it runs.
        type(service_t), intent(in) :: service
        type(status_t), intent(out) :: status
        call switch(service, .true., status)
    end subroutine service_start

    subroutine service_stop(service, status)
        type(service_t), intent(in) :: service
        type(status_t), intent(out) :: status
        call switch(service, .false., status)
    end subroutine service_stop

    subroutine switch(service, on, status)
        type(service_t), intent(in) :: service
        logical, intent(in) :: on
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: file, text
        call check_name(service%name, status)
        if (.not. status%ok()) return
#ifdef FORTSTD_WINDOWS
        call report(status, host_service_switch(service%name, on, merge(LONGEST_START, service%patience, on)), &
            trim(merge('start', 'stop ', on)), service%name)
        associate (unused => file, unused_too => text); end associate
#else
        if (.not. IS_MACOS) then
            call systemctl(service, trim(merge('start', 'stop ', on)), status, service%name // '.service')
            return
        end if
        call launchd_domain(service, text)
        call entry_file(service, file, status)
        if (.not. status%ok()) return
        if (on) then
            call run('launchctl', words(['bootstrap']), status, text, file)
        else
            call run('launchctl', words(['bootout']), status, text // '/' // service%name)
        end if
        if (status%ok()) call wait_for_launchd(service, on, status)
#endif
    end subroutine switch

    subroutine wait_for_launchd(service, on, status)
        !! `launchctl` returns while the program still starts or stops.
        type(service_t), intent(in) :: service
        logical, intent(in) :: on
        type(status_t), intent(out) :: status
        integer(int64) :: deadline
        integer :: state
        deadline = time_steady() + 1000000000_int64 * merge(LONGEST_START, service%patience, on)
        do
            call service_state(service, state, status)
            if (.not. status%ok() .or. state == SERVICE_STOPPED .or. (on .and. state == SERVICE_RUNNING)) return
            if (time_steady() > deadline) exit
            call time_sleep(50000000_int64)
        end do
        status = status_fail(STD_ERR_IO, service%name // trim(merge(' does not start', ' does not stop ', on)))
    end subroutine wait_for_launchd

    subroutine service_state(service, state, status)
        type(service_t), intent(in) :: service
        integer, intent(out) :: state
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: file, text
        state = SERVICE_MISSING
        call check_name(service%name, status)
        if (.not. status%ok()) return
#ifdef FORTSTD_WINDOWS
        call report(status, host_service_state(service%name, state), 'state of', service%name)
        associate (unused => file, unused_too => text); end associate
#else
        call entry_file(service, file, status)
        if (.not. status%ok()) return
        if (.not. file_exists(file)) return
        state = SERVICE_STOPPED
        if (IS_MACOS) then
            call launchd_domain(service, text)
            call run('launchctl', words(['print']), status, text // '/' // service%name, output=file)
            if (status%ok()) state = SERVICE_CHANGING
            if (index(file, LF // TAB // 'state = running' // LF) > 0) state = SERVICE_RUNNING
            if (index(file, LF // TAB // 'state = not running' // LF) > 0) state = SERVICE_STOPPED
            status = status_t()
        else
            call systemctl(service, 'show', status, service%name // '.service', '--property=ActiveState', text)
            if (index(text, '=active') > 0) state = SERVICE_RUNNING
            if (index(text, '=activating') > 0 .or. index(text, '=deactivating') > 0) state = SERVICE_CHANGING
        end if
#endif
    end subroutine service_state

    subroutine service_read(service, status)
        !! Program, arguments and folder of the installed service with this
        !! name. On Windows a service has no folder.
        type(service_t), intent(inout) :: service
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: text, file
        call check_name(service%name, status)
        if (.not. status%ok()) return
#ifdef FORTSTD_WINDOWS
        call report(status, host_service_command(service%name, text), 'read the service', service%name)
        if (status%ok()) call read_command_line(text, .true., service)
        associate (unused => file); end associate
#else
        call entry_file(service, file, status)
        if (status%ok()) call file_read_all(file, text, status)
        if (.not. status%ok()) return
        if (IS_MACOS) call read_launchd_list(text, service)
        if (.not. IS_MACOS) call read_systemd_unit(text, service)
#endif
    end subroutine service_read

    ! entries

    subroutine complete(service, whole, status)
        !! With what stands for a missing title and program.
        type(service_t), intent(in) :: service
        type(service_t), intent(out) :: whole
        type(status_t), intent(out) :: status
        whole = service
        call check_name(service%name, status)
        if (.not. status%ok()) return
        if (.not. allocated(whole%title)) whole%title = whole%name
        if (.not. allocated(whole%program)) call program_own(whole%program, status)
        if (.not. status%ok()) return
        if (scan(whole%title, LF // achar(13) // achar(0)) > 0) &
            status = status_fail(STD_ERR_ARGUMENT, 'install ' // whole%name // ': the title has several lines')
        if (allocated(whole%user) .and. .not. whole%for_computer) &
            status = status_fail(STD_ERR_ARGUMENT, 'install ' // whole%name // ': only services of the computer have a user')
    end subroutine complete

    subroutine check_name(name, status)
        !! It becomes a file name and an argument.
        character(len=:), allocatable, intent(in) :: name
        type(status_t), intent(out) :: status
        character(*), parameter :: ALLOWED = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789.-_'
        logical :: is_good
        is_good = allocated(name)
        if (is_good) is_good = len(name) > 0 .and. len(name) <= 80 .and. verify(name, ALLOWED) == 0
        if (is_good) is_good = scan(name(1:1), '.-') == 0
        if (.not. is_good) status = status_fail(STD_ERR_ARGUMENT, 'service: not a name for one')
    end subroutine check_name

    subroutine systemd_unit(service, text)
        !! The file for systemd. A service that starts may take as long as it
        !! needs, since a restart would only begin again.
        type(service_t), intent(in) :: service
        character(len=:), allocatable, intent(out) :: text
        character(len=:), allocatable :: line
        character(len=12) :: digits
        call escaped(service%title, '%', line)
        text = '[Unit]' // LF // 'Description=' // line // LF
        if (service%for_computer) &
            text = text // 'Wants=network-online.target' // LF // 'After=network-online.target' // LF
        call command_line(service, .false., line)
        text = text // LF // '[Service]' // LF // 'Type=notify' // LF // 'ExecStart=' // line // LF
        if (allocated(service%folder)) then
            call escaped(service%folder, '%', line)
            text = text // 'WorkingDirectory=' // line // LF
        end if
        if (allocated(service%user)) text = text // 'User=' // service%user // LF
        write (digits, '(i0)') service%pause
        text = text // 'Restart=on-failure' // LF // 'RestartSec=' // trim(digits) // LF
        write (digits, '(i0)') service%patience
        text = text // 'TimeoutStartSec=infinity' // LF // 'TimeoutStopSec=' // trim(digits) // LF // &
            'NoNewPrivileges=yes' // LF
        if (service%for_computer) text = text // 'LimitNOFILE=1048576' // LF
        text = text // LF // '[Install]' // LF // 'WantedBy=' // &
            trim(merge('multi-user.target', 'default.target   ', service%for_computer)) // LF
    end subroutine systemd_unit

    subroutine launchd_list(service, text)
        !! The file for launchd.
        type(service_t), intent(in) :: service
        character(len=:), allocatable, intent(out) :: text
        character(len=12) :: digits
        integer :: k
        text = '<?xml version="1.0" encoding="UTF-8"?>' // LF // &
            '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" ' // &
            '"http://www.apple.com/DTDs/PropertyList-1.0.dtd">' // LF // '<plist version="1.0">' // LF // '<dict>' // LF
        call add('key', 'Label')
        call add('string', service%name)
        call add('key', 'ProgramArguments')
        text = text // '<array>' // LF
        call add('string', service%program)
        do k = 1, service%arguments%n
            call add('string', service%arguments%items(k)%s)
        end do
        text = text // '</array>' // LF
        if (allocated(service%folder)) then
            call add('key', 'WorkingDirectory')
            call add('string', service%folder)
        end if
        if (allocated(service%user)) then
            call add('key', 'UserName')
            call add('string', service%user)
        end if
        call add('key', 'RunAtLoad')
        text = text // '<true/>' // LF
        call add('key', 'KeepAlive')
        text = text // '<dict>' // LF
        call add('key', 'SuccessfulExit')
        text = text // '<false/>' // LF // '</dict>' // LF
        call add('key', 'ThrottleInterval')
        write (digits, '(i0)') service%pause
        call add('integer', trim(digits))
        call add('key', 'ExitTimeOut')
        write (digits, '(i0)') service%patience
        call add('integer', trim(digits))
        text = text // '</dict>' // LF // '</plist>' // LF

    contains

        subroutine add(kind, value)
            character(*), intent(in) :: kind, value
            integer :: i
            text = text // '<' // kind // '>'
            do i = 1, len(value)
                select case (value(i:i))
                case ('&'); text = text // '&amp;'
                case ('<'); text = text // '&lt;'
                case ('>'); text = text // '&gt;'
                case default; text = text // value(i:i)
                end select
            end do
            text = text // '</' // kind // '>' // LF
        end subroutine add
    end subroutine launchd_list

    pure subroutine command_line(service, for_windows, line)
        !! Every part in quotes, as systemd or Windows read them.
        type(service_t), intent(in) :: service
        logical, intent(in) :: for_windows
        character(len=:), allocatable, intent(out) :: line
        character(len=:), allocatable :: part
        integer :: k
        line = ''
        do k = 0, service%arguments%n
            if (k == 0) part = service%program
            if (k > 0) part = service%arguments%items(k)%s
            if (for_windows) then
                call add_for_windows(line, part)
            else
                call add_for_systemd(line, part)
            end if
        end do
    end subroutine command_line

    pure subroutine add_for_windows(line, value)
        !! Backslashes count only before a quotation mark.
        character(len=:), allocatable, intent(inout) :: line
        character(*), intent(in) :: value
        integer :: i, n
        if (len(line) > 0) line = line // ' '
        line = line // '"'
        n = 0
        do i = 1, len(value)
            if (value(i:i) == '"') line = line // repeat('\', n + 1)
            n = merge(n + 1, 0, value(i:i) == '\')
            line = line // value(i:i)
        end do
        line = line // repeat('\', n) // '"'
    end subroutine add_for_windows

    pure subroutine add_for_systemd(line, value)
        character(len=:), allocatable, intent(inout) :: line
        character(*), intent(in) :: value
        character(len=:), allocatable :: once
        integer :: i
        call escaped(value, '%$', once)
        if (len(line) > 0) line = line // ' '
        line = line // '"'
        do i = 1, len(once)
            if (scan(once(i:i), '"\') > 0) line = line // '\'
            if (once(i:i) == LF) then
                line = line // '\n'
            else
                line = line // once(i:i)
            end if
        end do
        line = line // '"'
    end subroutine add_for_systemd

    pure subroutine escaped(value, signs, text)
        !! Each of the signs twice.
        character(*), intent(in) :: value, signs
        character(len=:), allocatable, intent(out) :: text
        integer :: i
        text = ''
        do i = 1, len(value)
            if (scan(value(i:i), signs) > 0) text = text // value(i:i)
            text = text // value(i:i)
        end do
    end subroutine escaped

#ifndef FORTSTD_WINDOWS
    subroutine entry_file(service, file, status)
        !! Where the system looks for the entry.
        type(service_t), intent(in) :: service
        character(len=:), allocatable, intent(out) :: file
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: home
        integer :: n
        if (service%for_computer) then
            file = '/etc/systemd/system/' // service%name // '.service'
            if (IS_MACOS) file = '/Library/LaunchDaemons/' // service%name // '.plist'
            return
        end if
        file = ''
        call get_environment_variable('HOME', length=n)
        if (n == 0) then
            status = status_fail(STD_ERR_NOT_FOUND, 'service: the variable HOME is not set')
            return
        end if
        allocate (character(len=n) :: home)
        call get_environment_variable('HOME', home)
        file = home // '/.config/systemd/user/' // service%name // '.service'
        if (IS_MACOS) file = home // '/Library/LaunchAgents/' // service%name // '.plist'
    end subroutine entry_file

    subroutine launchd_domain(service, text)
        type(service_t), intent(in) :: service
        character(len=:), allocatable, intent(out) :: text
        character(len=20) :: number
        text = 'system'
        if (service%for_computer) return
        write (number, '("gui/", i0)') system_user_id()
        text = trim(number)
    end subroutine launchd_domain

    subroutine systemctl(service, action, status, name, option, output)
        type(service_t), intent(in) :: service
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        character(*), intent(in), optional :: name, option
        character(len=:), allocatable, intent(out), optional :: output
        type(string_list_t) :: arguments
        if (.not. service%for_computer) call arguments%push('--user')
        call arguments%push('--no-ask-password')
        call arguments%push(action)
        call run('systemctl', arguments, status, name, option, output)
    end subroutine systemctl

    subroutine stay_without_login(status)
        type(status_t), intent(out) :: status
        call run('loginctl', words(['enable-linger']), status)
        if (.not. status%ok()) status%message = 'the service runs only while the user is logged in: ' // status%message
    end subroutine stay_without_login

    function words(list) result(arguments)
        character(*), intent(in) :: list(:)
        type(string_list_t) :: arguments
        integer :: k
        do k = 1, size(list)
            call arguments%push(trim(list(k)))
        end do
    end function words

    subroutine run(program, arguments, status, first, second, output)
        !! A program of the system, whose words become the message of an error.
        character(*), intent(in) :: program
        type(string_list_t), intent(in) :: arguments
        type(status_t), intent(out) :: status
        character(*), intent(in), optional :: first, second
        character(len=:), allocatable, intent(out), optional :: output
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: said, complaint
        integer(int64), parameter :: LIMIT = 120000000000_int64
        job%program = program
        job%arguments = arguments
        if (present(first)) call job%arguments%push(first)
        if (present(second)) call job%arguments%push(second)
        call program_run(job, result, status, output=said, error=complaint, limit=LIMIT)
        if (status%ok() .and. (result%exit_code /= 0 .or. result%timed_out)) &
            status = status_fail(STD_ERR_IO, program // ': ' // complaint(:last_sign(complaint)))
        if (present(output)) then
            output = ''
            if (allocated(said)) output = said
        end if
    end subroutine run

    pure integer function last_sign(text)
        character(*), intent(in) :: text
        last_sign = verify(text, LF // ' ', back=.true.)
    end function last_sign
#endif

end module fortstd_service
