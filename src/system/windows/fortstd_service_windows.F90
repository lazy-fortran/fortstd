module fortstd_service_windows
#ifdef FORTSTD_WINDOWS
    !! Services of Windows. Their manager calls `main` on a thread of its own
    !! and `handle` whenever it wants something. Each function returns 0 or
    !! the error number of the system.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_windows, only: narrow, wide, host_ask_stop
    use fortstd_parallel, only: background_t, background_start, background_leave, lock_t, lock_take, lock_give, &
        bell_t, bell_wait, bell_ring
    use fortstd_service_types
    use fortstd_system, only: time_sleep, time_steady
    implicit none
    private

    public :: host_service_begin, host_service_tell, host_service_end
    public :: host_service_install, host_service_remove, host_service_switch, host_service_state, host_service_command

    integer, parameter :: DW = c_int32_t, WC = c_int16_t, HND = c_intptr_t
    integer(DW), parameter :: ALL_OF_MANAGER = int(z'F003F', DW), ALL_OF_SERVICE = int(z'F01FF', DW), &
        CONNECT = 1, QUERY = 4, QUERY_CONFIG = 1, OWN_PROCESS = 16, AT_START = 2, LOG_ERROR = 1
    integer(DW), parameter :: STOPPED = 1, START_PENDING = 2, STOP_PENDING = 3, RUNNING = 4
    integer(DW), parameter :: DO_STOP = 1, DO_INTERROGATE = 4, DO_SHUTDOWN = 5
    integer(DW), parameter :: CHANGE_TITLE = 1, CHANGE_FAILURE = 2, CHANGE_FAILURE_FLAG = 4, RESTART = 1
    integer(DW), parameter :: NOT_IMPLEMENTED = 120, ALREADY_RUNNING = 1056, NO_SUCH_SERVICE = 1060, &
        NOT_ACTIVE = 1062, NOT_FROM_MANAGER = 1063, TIMED_OUT = 1053, OWN_CODE = 1066

    type, bind(C) :: state_t
        !! SERVICE_STATUS
        integer(DW) :: kind = OWN_PROCESS, state = STOPPED, accepts = 0, code = 0, own_code = 0, checkpoint = 0, &
            hint = 0
    end type state_t

    type, bind(C) :: config_t
        !! The beginning of QUERY_SERVICE_CONFIGW
        integer(DW) :: kind = 0, start = 0, errors = 0
        type(c_ptr) :: command = c_null_ptr
    end type config_t

    type, bind(C) :: entry_t
        type(c_ptr) :: name = c_null_ptr
        type(c_funptr) :: main = c_null_funptr
    end type entry_t

    type, bind(C) :: failure_t
        !! SERVICE_FAILURE_ACTIONSW
        integer(DW) :: forget = 86400, pad = 0
        type(c_ptr) :: message = c_null_ptr, command = c_null_ptr
        integer(DW) :: count = 1, pad_2 = 0
        type(c_ptr) :: actions = c_null_ptr
    end type failure_t

    interface
        function w_manager(computer, database, rights) bind(C, name='OpenSCManagerW') result(h)
            import :: c_ptr, DW, HND
            type(c_ptr), value :: computer, database
            integer(DW), value :: rights
            integer(HND) :: h
        end function w_manager

        function w_create(manager, name, title, rights, kind, start, errors, command, group, tag, needs, user, &
                password) bind(C, name='CreateServiceW') result(h)
            import :: c_ptr, DW, HND, WC
            integer(HND), value :: manager
            integer(WC), intent(in) :: name(*), title(*), command(*)
            integer(DW), value :: rights, kind, start, errors
            type(c_ptr), value :: group, tag, needs, user, password
            integer(HND) :: h
        end function w_create

        function w_open(manager, name, rights) bind(C, name='OpenServiceW') result(h)
            import :: DW, HND, WC
            integer(HND), value :: manager
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: rights
            integer(HND) :: h
        end function w_open

        function w_close(h) bind(C, name='CloseServiceHandle') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_close

        function w_change(h, what, record) bind(C, name='ChangeServiceConfig2W') result(ok)
            import :: HND, DW, c_ptr, c_int
            integer(HND), value :: h
            integer(DW), value :: what
            type(c_ptr), value :: record
            integer(c_int) :: ok
        end function w_change

        function w_delete(h) bind(C, name='DeleteService') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_delete

        function w_start(h, n, arguments) bind(C, name='StartServiceW') result(ok)
            import :: HND, DW, c_ptr, c_int
            integer(HND), value :: h
            integer(DW), value :: n
            type(c_ptr), value :: arguments
            integer(c_int) :: ok
        end function w_start

        function w_control(h, what, state) bind(C, name='ControlService') result(ok)
            import :: HND, DW, c_int, state_t
            integer(HND), value :: h
            integer(DW), value :: what
            type(state_t), intent(out) :: state
            integer(c_int) :: ok
        end function w_control

        function w_query(h, state) bind(C, name='QueryServiceStatus') result(ok)
            import :: HND, c_int, state_t
            integer(HND), value :: h
            type(state_t), intent(out) :: state
            integer(c_int) :: ok
        end function w_query

        function w_config(h, config, room, needed) bind(C, name='QueryServiceConfigW') result(ok)
            import :: c_int, c_ptr, DW, HND
            integer(HND), value :: h
            type(c_ptr), value :: config
            integer(DW), value :: room
            integer(DW), intent(out) :: needed
            integer(c_int) :: ok
        end function w_config

        function w_dispatch(table) bind(C, name='StartServiceCtrlDispatcherW') result(ok)
            import :: c_int, entry_t
            type(entry_t), intent(in) :: table(*)
            integer(c_int) :: ok
        end function w_dispatch

        function w_register(name, handler, context) bind(C, name='RegisterServiceCtrlHandlerExW') result(h)
            import :: c_ptr, c_funptr, HND, WC
            integer(WC), intent(in) :: name(*)
            type(c_funptr), value :: handler
            type(c_ptr), value :: context
            integer(HND) :: h
        end function w_register

        function w_set(h, state) bind(C, name='SetServiceStatus') result(ok)
            import :: HND, c_int, state_t
            integer(HND), value :: h
            type(state_t), intent(in) :: state
            integer(c_int) :: ok
        end function w_set

        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error
    end interface

    integer(WC), allocatable, target, save :: own_name(:)
    type(state_t), save :: own_state
    integer(HND), save :: own_handle = 0
    type(lock_t), save :: lock
    type(bell_t), save :: bell
    logical, save :: is_known = .false.         ! whether the manager has started the program
    integer(DW), save :: own_error = 0

contains

    ! in the service

    integer(c_int) function host_service_begin(name, is_service) result(e)
        character(*), intent(in) :: name
        logical, intent(out) :: is_service
        type(background_t) :: thread
        own_name = wide(name)
        is_known = .false.
        call background_start(thread, dispatch, c_null_ptr)
        call background_leave(thread)
        call lock_take(lock)
        do while (.not. is_known)
            call bell_wait(bell, lock)
        end do
        is_service = own_handle /= 0
        e = own_error
        call lock_give(lock)
        if (e == NOT_FROM_MANAGER) e = 0
    end function host_service_begin

    recursive subroutine dispatch(context)
        !! Lasts as long as the service.
        type(c_ptr), intent(in) :: context
        type(entry_t) :: table(2)
        associate (unused => context); end associate
        table(1) = entry_t(c_loc(own_name), c_funloc(main))
        if (w_dispatch(table) == 0) call know(0_HND, w_last_error())
    end subroutine dispatch

    recursive subroutine main(n, arguments) bind(C, name='')
        integer(DW), value :: n
        type(c_ptr), value :: arguments
        integer(HND) :: h
        associate (unused => n, unused_too => arguments); end associate
        h = w_register(own_name, c_funloc(handle), c_null_ptr)
        own_error = 0
        if (h == 0) own_error = w_last_error()
        own_handle = h
        ! before the program goes on and says that it runs
        if (h /= 0) call set_state(START_PENDING, 0)
        call know(h, own_error)
    end subroutine main

    subroutine know(h, e)
        integer(HND), intent(in) :: h
        integer(DW), intent(in) :: e
        call lock_take(lock)
        own_handle = h
        own_error = e
        is_known = .true.
        call bell_ring(bell)
        call lock_give(lock)
    end subroutine know

    recursive integer(DW) function handle(what, kind, data, context) bind(C, name='')
        integer(DW), value :: what, kind
        type(c_ptr), value :: data, context
        associate (unused => kind, unused_too => data, unused_3 => context); end associate
        handle = 0
        select case (what)
        case (DO_STOP, DO_SHUTDOWN)
            call set_state(STOP_PENDING, 0)
            call host_ask_stop()
        case (DO_INTERROGATE)
        case default
            handle = NOT_IMPLEMENTED
        end select
    end function handle

    recursive subroutine set_state(state, code)
        integer(DW), intent(in) :: state
        integer, intent(in) :: code
        integer(c_int) :: ignored
        call lock_take(lock)
        own_state%checkpoint = own_state%checkpoint + 1
        own_state%state = state
        own_state%accepts = 0
        if (state == RUNNING) own_state%accepts = 5     ! stop, end of the system
        own_state%hint = 0
        if (state == START_PENDING .or. state == STOP_PENDING) own_state%hint = 120000
        if (state == RUNNING .or. state == STOPPED) own_state%checkpoint = 0
        if (code /= 0) own_state%code = OWN_CODE
        own_state%own_code = code
        ignored = w_set(own_handle, own_state)
        call lock_give(lock)
    end subroutine set_state

    subroutine host_service_tell(is_ready, text)
        logical, intent(in) :: is_ready
        character(*), intent(in) :: text
        associate (unused => text); end associate
        if (own_handle == 0) return
        if (is_ready) then
            call set_state(RUNNING, 0)
        else if (own_state%state /= RUNNING) then
            call set_state(own_state%state, 0)
        end if
    end subroutine host_service_tell

    subroutine host_service_end(code)
        integer, intent(in) :: code
        if (own_handle /= 0) call set_state(STOPPED, code)
    end subroutine host_service_end

    ! from outside

    integer(c_int) function open_service(name, rights, manager, h) result(e)
        character(*), intent(in) :: name
        integer(DW), intent(in) :: rights
        integer(HND), intent(out) :: manager, h
        integer(c_int) :: ignored
        e = 0
        h = 0
        manager = w_manager(c_null_ptr, c_null_ptr, CONNECT)
        if (manager /= 0) h = w_open(manager, wide(name), rights)
        if (h == 0) e = w_last_error()
        if (h == 0 .and. manager /= 0) ignored = w_close(manager)
    end function open_service

    subroutine close_both(manager, h)
        integer(HND), intent(in) :: manager, h
        integer(c_int) :: ignored
        ignored = w_close(h)
        ignored = w_close(manager)
    end subroutine close_both

    integer(c_int) function host_service_install(service, command) result(e)
        type(service_t), intent(in) :: service
        character(*), intent(in) :: command
        integer(WC), allocatable, target :: text(:), user(:)
        type(c_ptr), target :: title
        type(c_ptr) :: account
        type(failure_t), target :: failure
        integer(DW), target :: action(2), on
        integer(HND) :: manager, h
        integer(c_int) :: ignored
        e = 0
        manager = w_manager(c_null_ptr, c_null_ptr, ALL_OF_MANAGER)
        if (manager == 0) then
            e = w_last_error()
            return
        end if
        account = c_null_ptr                    ! LocalSystem, who may do everything
        if (allocated(service%user)) then
            user = wide(service%user)
            account = c_loc(user)
        end if
        h = w_create(manager, wide(service%name), wide(service%title), ALL_OF_SERVICE, OWN_PROCESS, AT_START, &
            LOG_ERROR, wide(command), c_null_ptr, c_null_ptr, c_null_ptr, account, c_null_ptr)
        if (h == 0) then
            e = w_last_error()
            ignored = w_close(manager)
            return
        end if
        text = wide(service%title)
        title = c_loc(text)
        ignored = w_change(h, CHANGE_TITLE, c_loc(title))
        action = [RESTART, int(1000 * service%pause, DW)]
        failure%actions = c_loc(action)
        on = 1                                  ! also after an end with an error
        if (w_change(h, CHANGE_FAILURE, c_loc(failure)) == 0) e = w_last_error()
        ignored = w_change(h, CHANGE_FAILURE_FLAG, c_loc(on))
        call close_both(manager, h)
    end function host_service_install

    integer(c_int) function host_service_remove(name) result(e)
        character(*), intent(in) :: name
        integer(HND) :: manager, h
        e = open_service(name, ALL_OF_SERVICE, manager, h)
        if (e == NO_SUCH_SERVICE) e = 0
        if (h == 0) return
        if (w_delete(h) == 0) e = w_last_error()
        call close_both(manager, h)
    end function host_service_remove

    integer(c_int) function host_service_switch(name, on, patience) result(e)
        !! Returns when it runs or has stopped.
        character(*), intent(in) :: name
        logical, intent(in) :: on
        integer, intent(in) :: patience
        type(state_t) :: state
        integer(HND) :: manager, h
        integer(int64) :: deadline
        integer(DW) :: goal
        e = open_service(name, ALL_OF_SERVICE, manager, h)
        if (e /= 0) return
        goal = merge(RUNNING, STOPPED, on)
        if (on) then
            if (w_start(h, 0_DW, c_null_ptr) == 0) e = w_last_error()
            if (e == ALREADY_RUNNING) e = 0
        else
            if (w_control(h, DO_STOP, state) == 0) e = w_last_error()
            if (e == NOT_ACTIVE) e = 0
        end if
        deadline = time_steady() + 1000000000_int64 * patience
        do while (e == 0)
            if (w_query(h, state) == 0) then
                e = w_last_error()
            else if (state%state == goal) then
                exit
            else if (time_steady() > deadline .or. (on .and. state%state == STOPPED)) then
                e = TIMED_OUT
            else
                call time_sleep(50000000_int64)
            end if
        end do
        call close_both(manager, h)
    end function host_service_switch

    integer(c_int) function host_service_state(name, state) result(e)
        character(*), intent(in) :: name
        integer, intent(out) :: state
        type(state_t) :: found
        integer(HND) :: manager, h
        state = SERVICE_MISSING
        e = open_service(name, QUERY, manager, h)
        if (e == NO_SUCH_SERVICE) e = 0
        if (h == 0) return
        if (w_query(h, found) == 0) then
            e = w_last_error()
        else if (found%state == RUNNING) then
            state = SERVICE_RUNNING
        else if (found%state == STOPPED) then
            state = SERVICE_STOPPED
        else
            state = SERVICE_CHANGING
        end if
        call close_both(manager, h)
    end function host_service_state

    integer(c_int) function host_service_command(name, command) result(e)
        !! The line that starts it.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: command
        integer(int64), target :: room(1024)            ! 8 KB, more than it ever takes
        type(config_t), pointer :: config
        integer(WC), pointer :: letters(:)
        integer(HND) :: manager, h
        integer(DW) :: needed
        integer :: n
        command = ''
        e = open_service(name, QUERY_CONFIG, manager, h)
        if (e /= 0) return
        if (w_config(h, c_loc(room), int(8 * size(room), DW), needed) == 0) e = w_last_error()
        call close_both(manager, h)
        if (e /= 0) return
        call c_f_pointer(c_loc(room), config)
        call c_f_pointer(config%command, letters, [4 * size(room)])
        n = 0
        do while (letters(n + 1) /= 0)
            n = n + 1
        end do
        call narrow(letters(:n), command)
    end function host_service_command
#endif
end module fortstd_service_windows
