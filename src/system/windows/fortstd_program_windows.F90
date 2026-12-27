module fortstd_program_windows
#ifdef FORTSTD_WINDOWS
    !! Programs and waiting on Windows through kernel32. A job object holds a
    !! program with its descendants. A completion port is the queue: every
    !! source has one running operation, whose end arrives there. Each function
    !! returns 0 or the error number of the system.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_program_types
    use fortstd_string, only: string_list_t, to_lower, to_upper
    use fortstd_system_types, only: NO_HANDLE, file_info_t, folder_t, KIND_FOLDER
    use fortstd_host_windows, only: host_close, host_info, wide, narrow
    use fortstd_terminal_types, only: terminal_size_t
    use fortstd_terminal_windows, only: term_create, term_set_size, term_end, term_take
    use fortstd_network_windows, only: net_accept_begin, net_accept_end, net_close
    implicit none
    private

    public :: jobs_start, jobs_collect, jobs_stop, jobs_release, jobs_measure, jobs_hold, jobs_let_go, &
        jobs_environment, jobs_replace, jobs_arguments, jobs_resize
    public :: queue_make, queue_add, queue_take, queue_drop, queue_destroy, queue_signal
    public :: own_input

    integer, parameter :: DW = c_int32_t, WC = c_int16_t, HND = c_intptr_t
    integer(HND), parameter :: INVALID = -1, THIS_PROCESS = -1
    integer(DW), parameter :: GENERIC_READ = -2147483647_DW - 1_DW, GENERIC_WRITE = int(z'40000000', DW), &
        READ_ATTRIBUTES = 128, SHARE_ALL = 7, OPEN_EXISTING = 3
    integer(DW), parameter :: PIPE_INBOUND = 1, PIPE_OUTBOUND = 2, FIRST_INSTANCE = int(z'80000', DW), &
        OVERLAPPED = int(z'40000000', DW), REJECT_REMOTE = 8
    integer(DW), parameter :: SUSPENDED = 4, UNICODE_ENVIRONMENT = 1024, EXTENDED_INFO = int(z'80000', DW), &
        NO_WINDOW = int(z'8000000', DW), USE_HANDLES = 256
    integer(c_size_t), parameter :: HANDLE_LIST = int(z'20002', c_size_t), &
        TERMINAL = int(z'20016', c_size_t)
    integer(DW), parameter :: KILL_ON_CLOSE = int(z'2000', DW)
    integer(c_int), parameter :: JOB_ACCOUNTING = 1, JOB_TRANSFERS = 8, JOB_LIMITS = 9
    integer(DW), parameter :: ERR_ACCESS_DENIED = 5, ERR_INVALID_PARAMETER = 87, ERR_BROKEN_PIPE = 109, &
        ERR_NO_DATA = 232, ERR_NOT_CONNECTED = 233, ERR_ABORTED = 995, ERR_PENDING = 997, ERR_GIVEN_UP = 64
    integer(DW), parameter :: LIST_FOLDER = 1, FOLDER_ITSELF = int(z'2000000', DW), &
        NAME_SIZE_TIME = 1 + 2 + 8 + 16, ATTRIBUTES_SECURITY = 4 + 256, ERR_TOO_MANY_CHANGES = 1022
    integer(DW), parameter :: STOPPED_CODE = 137        ! as of a killed program in a shell
    integer(c_intptr_t), parameter :: KEY_WAKE = 1
    ! add data, read attributes and wait. Without the right to write, Windows
    ! puts everything at the end.
    integer(DW), parameter :: APPEND_ONLY = int(z'100084', DW)
    integer, parameter :: BLOCK = 65536

    type, bind(C) :: overlapped_t
        integer(c_intptr_t) :: internal = 0, internal_high = 0
        integer(DW) :: offset = 0, offset_high = 0
        integer(HND) :: event = 0
    end type overlapped_t

    type, bind(C) :: notice_t
        !! What the thread of the system needs to report the end of a program.
        integer(HND) :: port = 0
        type(c_ptr) :: token = c_null_ptr
        integer(c_int) :: fired = 0
    end type notice_t

    type :: operation_t
        type(overlapped_t) :: position
        type(notice_t) :: notice
        integer(HND) :: wait = 0
        integer(DW) :: error = 0
        integer(int64) :: accepted = NO_HANDLE
        character(kind=c_char) :: buffer(BLOCK)
    end type operation_t

    type, bind(C) :: security_t
        integer(DW) :: size = 24, pad = 0
        type(c_ptr) :: descriptor = c_null_ptr
        integer(c_int) :: inherit = 1, pad2 = 0
    end type security_t

    type, bind(C) :: startup_t
        integer(DW) :: size = 112, pad = 0
        type(c_ptr) :: reserved = c_null_ptr, desktop = c_null_ptr, title = c_null_ptr
        integer(DW) :: place(7) = 0, flags = USE_HANDLES
        integer(WC) :: show = 0, reserved_size = 0
        integer(DW) :: pad2 = 0
        type(c_ptr) :: reserved2 = c_null_ptr
        integer(HND) :: streams(3) = 0
        type(c_ptr) :: attributes = c_null_ptr
    end type startup_t

    type, bind(C) :: process_t
        integer(HND) :: process = 0, thread = 0
        integer(DW) :: id = 0, thread_id = 0
    end type process_t

    interface
        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error

        function w_create_process(program, command, security, thread_security, inherit, flags, environment, &
                folder, startup, process) bind(C, name='CreateProcessW') result(ok)
            import :: DW, WC, c_int, c_ptr, startup_t, process_t
            integer(WC), intent(in) :: program(*)
            integer(WC), intent(inout) :: command(*)
            type(c_ptr), value :: security, thread_security, environment, folder
            integer(c_int), value :: inherit
            integer(DW), value :: flags
            type(startup_t), intent(in) :: startup
            type(process_t), intent(inout) :: process
            integer(c_int) :: ok
        end function w_create_process

        function w_attributes_init(list, n, flags, size) bind(C, name='InitializeProcThreadAttributeList') &
                result(ok)
            import :: DW, c_int, c_ptr, c_size_t
            type(c_ptr), value :: list
            integer(DW), value :: n, flags
            integer(c_size_t), intent(inout) :: size
            integer(c_int) :: ok
        end function w_attributes_init

        function w_attributes_update(list, flags, attribute, value, size, old, old_size) &
                bind(C, name='UpdateProcThreadAttribute') result(ok)
            import :: DW, c_int, c_ptr, c_size_t
            type(c_ptr), value :: list, value, old, old_size
            integer(DW), value :: flags
            integer(c_size_t), value :: attribute, size
            integer(c_int) :: ok
        end function w_attributes_update

        subroutine w_attributes_delete(list) bind(C, name='DeleteProcThreadAttributeList')
            import :: c_ptr
            type(c_ptr), value :: list
        end subroutine w_attributes_delete

        function w_duplicate(from, handle, to, copy, access, inherit, options) &
                bind(C, name='DuplicateHandle') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: from, handle, to
            integer(HND), intent(out) :: copy
            integer(DW), value :: access, options
            integer(c_int), value :: inherit
            integer(c_int) :: ok
        end function w_duplicate

        function w_standard_handle(which) bind(C, name='GetStdHandle') result(h)
            import :: DW, HND
            integer(DW), value :: which
            integer(HND) :: h
        end function w_standard_handle

        function w_create_file(name, access, share, security, creation, flags, template) &
                bind(C, name='CreateFileW') result(h)
            import :: DW, WC, HND, security_t
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: access, share, creation, flags
            type(security_t), intent(in) :: security
            integer(HND), value :: template
            integer(HND) :: h
        end function w_create_file

        function w_create_pipe(name, mode, kind, instances, out_size, in_size, time, security) &
                bind(C, name='CreateNamedPipeW') result(h)
            import :: DW, WC, HND, c_ptr
            integer(WC), intent(in) :: name(*)
            integer(DW), value :: mode, kind, instances, out_size, in_size, time
            type(c_ptr), value :: security
            integer(HND) :: h
        end function w_create_pipe

        function w_seek(h, distance, position, from) bind(C, name='SetFilePointerEx') result(ok)
            import :: DW, HND, c_int, c_int64_t, c_ptr
            integer(HND), value :: h
            integer(c_int64_t), value :: distance
            type(c_ptr), value :: position
            integer(DW), value :: from
            integer(c_int) :: ok
        end function w_seek

        function w_create_job(security, name) bind(C, name='CreateJobObjectW') result(h)
            import :: HND, c_ptr
            type(c_ptr), value :: security, name
            integer(HND) :: h
        end function w_create_job

        function w_set_job(job, class, info, size) bind(C, name='SetInformationJobObject') result(ok)
            import :: DW, HND, c_int, c_int64_t
            integer(HND), value :: job
            integer(c_int), value :: class
            integer(c_int64_t), intent(in) :: info(*)
            integer(DW), value :: size
            integer(c_int) :: ok
        end function w_set_job

        function w_query_job(job, class, info, size, needed) bind(C, name='QueryInformationJobObject') &
                result(ok)
            import :: DW, HND, c_int, c_int64_t, c_ptr
            integer(HND), value :: job
            integer(c_int), value :: class
            integer(c_int64_t), intent(inout) :: info(*)
            integer(DW), value :: size
            type(c_ptr), value :: needed
            integer(c_int) :: ok
        end function w_query_job

        function w_assign(job, process) bind(C, name='AssignProcessToJobObject') result(ok)
            import :: HND, c_int
            integer(HND), value :: job, process
            integer(c_int) :: ok
        end function w_assign

        function w_end_job(job, code) bind(C, name='TerminateJobObject') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: job
            integer(DW), value :: code
            integer(c_int) :: ok
        end function w_end_job

        function w_end_process(process, code) bind(C, name='TerminateProcess') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: process
            integer(DW), value :: code
            integer(c_int) :: ok
        end function w_end_process

        function w_resume(thread) bind(C, name='ResumeThread') result(count)
            import :: DW, HND
            integer(HND), value :: thread
            integer(DW) :: count
        end function w_resume

        function w_wait(handle, ms) bind(C, name='WaitForSingleObject') result(state)
            import :: DW, HND
            integer(HND), value :: handle
            integer(DW), value :: ms
            integer(DW) :: state
        end function w_wait

        function w_exit_code(process, code) bind(C, name='GetExitCodeProcess') result(ok)
            import :: DW, HND, c_int
            integer(HND), value :: process
            integer(DW), intent(out) :: code
            integer(c_int) :: ok
        end function w_exit_code

        subroutine w_sleep(ms) bind(C, name='Sleep')
            import :: DW
            integer(DW), value :: ms
        end subroutine w_sleep

        function w_times(process, created, ended, system, user) bind(C, name='GetProcessTimes') result(ok)
            import :: HND, c_int64_t, c_int
            integer(HND), value :: process
            integer(c_int64_t), intent(out) :: created, ended, system, user
            integer(c_int) :: ok
        end function w_times

        function w_counter(count) bind(C, name='QueryPerformanceCounter') result(ok)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(out) :: count
            integer(c_int) :: ok
        end function w_counter

        function w_process_id() bind(C, name='GetCurrentProcessId') result(id)
            import :: DW
            integer(DW) :: id
        end function w_process_id

        function w_environment() bind(C, name='GetEnvironmentStringsW') result(block)
            import :: c_ptr
            type(c_ptr) :: block
        end function w_environment

        function w_free_environment(block) bind(C, name='FreeEnvironmentStringsW') result(ok)
            import :: c_int, c_ptr
            type(c_ptr), value :: block
            integer(c_int) :: ok
        end function w_free_environment

        function w_command_line() bind(C, name='GetCommandLineW') result(line)
            import :: c_ptr
            type(c_ptr) :: line
        end function w_command_line

        function w_split_line(line, n) bind(C, name='CommandLineToArgvW') result(words)
            import :: c_int, c_ptr
            type(c_ptr), value :: line
            integer(c_int), intent(out) :: n
            type(c_ptr) :: words
        end function w_split_line

        function w_free(memory) bind(C, name='LocalFree') result(rest)
            import :: c_ptr
            type(c_ptr), value :: memory
            type(c_ptr) :: rest
        end function w_free

        function w_length(text) bind(C, name='lstrlenW') result(n)
            import :: c_int, c_ptr
            type(c_ptr), value :: text
            integer(c_int) :: n
        end function w_length

        function w_port(handle, port, key, threads) bind(C, name='CreateIoCompletionPort') result(h)
            import :: DW, HND, c_intptr_t
            integer(HND), value :: handle, port
            integer(c_intptr_t), value :: key
            integer(DW), value :: threads
            integer(HND) :: h
        end function w_port

        function w_next(port, bytes, key, token, ms) bind(C, name='GetQueuedCompletionStatus') result(ok)
            import :: DW, HND, c_int, c_intptr_t, c_ptr
            integer(HND), value :: port
            integer(DW), intent(out) :: bytes
            integer(c_intptr_t), intent(out) :: key
            type(c_ptr), intent(out) :: token
            integer(DW), value :: ms
            integer(c_int) :: ok
        end function w_next

        function w_post(port, bytes, key, token) bind(C, name='PostQueuedCompletionStatus') result(ok)
            import :: DW, HND, c_int, c_intptr_t, c_ptr
            integer(HND), value :: port
            integer(DW), value :: bytes
            integer(c_intptr_t), value :: key
            type(c_ptr), value :: token
            integer(c_int) :: ok
        end function w_post

        function w_file_type(h) bind(C, name='GetFileType') result(kind)
            import :: DW, HND
            integer(HND), value :: h
            integer(DW) :: kind
        end function w_file_type

        function w_peek(h, buffer, n, got, available, left) bind(C, name='PeekNamedPipe') result(ok)
            import :: DW, HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: buffer, got, left
            integer(DW), value :: n
            integer(DW), intent(out) :: available
            integer(c_int) :: ok
        end function w_peek

        function w_read(h, buffer, n, got, token) bind(C, name='ReadFile') result(ok)
            import :: DW, HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: buffer, got, token
            integer(DW), value :: n
            integer(c_int) :: ok
        end function w_read

        function w_write(h, buffer, n, done, token) bind(C, name='WriteFile') result(ok)
            import :: DW, HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: buffer, done, token
            integer(DW), value :: n
            integer(c_int) :: ok
        end function w_write

        function w_read_changes(h, buffer, n, below, what, got, token, callback) &
                bind(C, name='ReadDirectoryChangesW') result(ok)
            import :: DW, HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: buffer, got, token, callback
            integer(DW), value :: n, what
            integer(c_int), value :: below
            integer(c_int) :: ok
        end function w_read_changes

        function w_cancel(h, token) bind(C, name='CancelIoEx') result(ok)
            import :: HND, c_int, c_ptr
            integer(HND), value :: h
            type(c_ptr), value :: token
            integer(c_int) :: ok
        end function w_cancel

        function w_register(wait, object, callback, context, ms, flags) &
                bind(C, name='RegisterWaitForSingleObject') result(ok)
            import :: DW, HND, c_int, c_ptr, c_funptr
            integer(HND), intent(out) :: wait
            integer(HND), value :: object
            type(c_funptr), value :: callback
            type(c_ptr), value :: context
            integer(DW), value :: ms, flags
            integer(c_int) :: ok
        end function w_register

        function w_unregister(wait, event) bind(C, name='UnregisterWaitEx') result(ok)
            import :: HND, c_int
            integer(HND), value :: wait, event
            integer(c_int) :: ok
        end function w_unregister
    end interface

contains

    integer(c_int) function outcome(ok)
        integer(c_int), intent(in) :: ok
        outcome = 0
        if (ok == 0) outcome = w_last_error()
    end function outcome

    subroutine drop_handle(h)
        integer(HND), intent(inout) :: h
        integer(c_int) :: e
        if (h /= 0 .and. h /= INVALID) e = host_close(int(h, int64))
        h = 0
    end subroutine drop_handle

    ! programs

    function quoted(argument) result(text)
        !! So that the usual rules for command lines give `argument` back.
        character(*), intent(in) :: argument
        character(len=:), allocatable :: text
        integer :: k, slashes
        if (len(argument) > 0 .and. scan(argument, ' "' // achar(9) // achar(10)) == 0) then
            text = argument
            return
        end if
        text = '"'
        slashes = 0
        do k = 1, len(argument)
            if (argument(k:k) == '\') then
                slashes = slashes + 1
            else
                ! backslashes count only in front of a quotation mark
                if (argument(k:k) == '"') text = text // repeat('\', slashes + 1)
                slashes = 0
            end if
            text = text // argument(k:k)
        end do
        text = text // repeat('\', slashes) // '"'
    end function quoted

    logical function is_script(program)
        character(*), intent(in) :: program
        character(len=4) :: ending
        is_script = .false.
        if (len(program) < 4) return
        ending = to_lower(program(len(program) - 3:))
        is_script = ending == '.bat' .or. ending == '.cmd'
    end function is_script

    function environment_block(list) result(w)
        !! Sorted without regard to case, as Windows expects it.
        type(string_list_t), intent(in) :: list
        integer(WC), allocatable, target :: w(:)
        integer(WC), allocatable :: one(:)
        integer :: order(list%n), k, j, at, total
        total = 2
        do k = 1, list%n
            order(k) = k
            do j = k, 2, -1
                if (.not. llt(to_upper(list%items(order(j))%s), to_upper(list%items(order(j - 1))%s))) exit
                order(j - 1:j) = [order(j), order(j - 1)]
            end do
            one = wide(list%items(k)%s)
            total = total + size(one)
        end do
        allocate (w(total))
        w = 0
        at = 0
        do k = 1, list%n
            one = wide(list%items(order(k))%s)
            w(at + 1:at + size(one)) = one
            at = at + size(one)
        end do
    end function environment_block

    subroutine jobs_environment(list)
        type(string_list_t), intent(out) :: list
        integer(WC), pointer :: w(:)
        character(len=:), allocatable :: text
        type(c_ptr) :: block
        integer(c_int) :: ok
        integer :: first, last
        block = w_environment()
        if (.not. c_associated(block)) return
        call c_f_pointer(block, w, [huge(1)])
        first = 1
        do while (w(first) /= 0)
            last = first
            do while (w(last + 1) /= 0)
                last = last + 1
            end do
            call narrow(w(first:last), text)
            ! names such as "=C:" keep the folder of each drive for cmd.exe
            if (text(1:1) /= '=') call list%push(text)
            first = last + 2
        end do
        ok = w_free_environment(block)
    end subroutine jobs_environment

    subroutine jobs_arguments(list)
        type(string_list_t), intent(out) :: list
        type(c_ptr), pointer :: words(:)
        integer(WC), pointer :: w(:)
        character(len=:), allocatable :: text
        type(c_ptr) :: all, word
        integer(c_int) :: n
        integer :: k
        all = w_split_line(w_command_line(), n)
        if (.not. c_associated(all)) return
        call c_f_pointer(all, words, [n])
        do k = 2, n
            word = words(k)
            call c_f_pointer(word, w, [w_length(word)])
            call narrow(w, text)
            call list%push(text)
        end do
        all = w_free(all)
    end subroutine jobs_arguments

    integer(c_int) function make_pipe(to_child, own, given) result(e)
        !! Anonymous pipes of Windows cannot be waited for, so this one has a
        !! name that is used once.
        logical, intent(in) :: to_child
        integer(HND), intent(out) :: own, given
        integer(c_int64_t) :: count
        integer(c_int) :: ok
        integer :: attempt
        character(len=80) :: name
        given = 0
        do attempt = 1, 100
            ok = w_counter(count)
            write (name, '(a,i0,a,i0,a,i0)') '\\.\pipe\fortstd-', w_process_id(), '-', count, '-', attempt
            own = w_create_pipe(wide(trim(name)), ior(ior(OVERLAPPED, FIRST_INSTANCE), &
                merge(PIPE_OUTBOUND, PIPE_INBOUND, to_child)), REJECT_REMOTE, 1_DW, int(BLOCK, DW), &
                int(BLOCK, DW), 0_DW, c_null_ptr)
            if (own /= INVALID) exit
            e = w_last_error()
            if (e /= ERR_ACCESS_DENIED) exit
        end do
        if (own == INVALID) then
            own = 0
            return
        end if
        e = 0
        given = w_create_file(wide(trim(name)), merge(GENERIC_READ, ior(GENERIC_WRITE, READ_ATTRIBUTES), &
            to_child), 0_DW, security_t(), OPEN_EXISTING, 0_DW, 0_HND)
        if (given == INVALID) then
            e = w_last_error()
            given = 0
            call drop_handle(own)
        end if
    end function make_pipe

    integer(c_int) function jobs_start(job, run) result(e)
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        type(startup_t) :: startup
        type(process_t) :: process
        integer(HND) :: own(3), given(3), object, console
        integer(HND), target :: passed(3)
        integer(c_int64_t) :: limits(18)
        integer(c_int64_t), target :: attributes(64)
        integer(WC), allocatable :: program(:), command(:)
        integer(WC), allocatable, target :: environment(:), folder(:)
        type(c_ptr) :: environment_at, folder_at
        character(len=:), allocatable :: line
        integer(c_size_t) :: room
        integer(DW) :: flags, resumed
        integer(c_int) :: ok
        integer :: k, n

        own = 0
        given = 0
        object = 0
        console = 0
        ! cmd.exe would read these letters as its own commands
        if (is_script(job%program)) then
            do k = 1, job%arguments%n
                if (scan(job%arguments%items(k)%s, '"%!^&|<>()' // achar(10) // achar(13)) > 0) then
                    e = ERR_INVALID_PARAMETER
                    return
                end if
            end do
        end if
        e = 0
        if (allocated(job%new_terminal)) then
            e = make_pipe(.true., own(1), given(1))
            if (e == 0) e = make_pipe(.false., own(2), given(2))
            if (e == 0) e = term_create(job%new_terminal, given(1), given(2), console)
            ! the console has them, the program does not
            call drop_handle(given(1))
            call drop_handle(given(2))
        else
            call lead(job%input, 1, .true.)
            call lead(job%output, 2, .false.)
            call lead(job%error, 3, .false.)
        end if
        if (e /= 0) then
            call clean_up()
            return
        end if

        n = 0
        do k = 1, 3
            startup%streams(k) = given(k)
            if (given(k) == 0) cycle
            if (any(passed(1:n) == given(k))) cycle
            n = n + 1
            passed(n) = given(k)
        end do
        room = 512
        ok = 1
        if (n > 0 .or. console /= 0) ok = w_attributes_init(c_loc(attributes), 1_DW, 0_DW, room)
        if (ok /= 0 .and. console /= 0) then
            ok = w_attributes_update(c_loc(attributes), 0_DW, TERMINAL, transfer(console, c_null_ptr), &
                8_c_size_t, c_null_ptr, c_null_ptr)
            startup%attributes = c_loc(attributes)
        else if (ok /= 0 .and. n > 0) then
            ok = w_attributes_update(c_loc(attributes), 0_DW, HANDLE_LIST, c_loc(passed), &
                int(n * 8, c_size_t), c_null_ptr, c_null_ptr)
            startup%attributes = c_loc(attributes)
        end if
        e = outcome(ok)

        if (e == 0) then
            program = wide(job%program)
            where (program == 47) program = 92
            line = '"' // job%program // '"'
            do k = 1, job%arguments%n
                line = line // ' ' // quoted(job%arguments%items(k)%s)
            end do
            command = wide(line)
            ! cmd would take "/cmd.exe" for its option /c
            command(2:size(program)) = program(:size(program) - 1)
            environment_at = c_null_ptr
            if (allocated(job%environment)) then
                environment = environment_block(job%environment)
                environment_at = c_loc(environment(1))
            end if
            folder_at = c_null_ptr
            if (job%folder%handle /= NO_HANDLE) then
                folder = wide(job%folder%path)
                where (folder == 47) folder = 92
                folder_at = c_loc(folder(1))
            end if
            flags = ior(ior(SUSPENDED, UNICODE_ENVIRONMENT), EXTENDED_INFO)
            if (.not. job%terminal .and. console == 0) flags = ior(flags, NO_WINDOW)
            object = w_create_job(c_null_ptr, c_null_ptr)
            if (object == 0) e = w_last_error()
            if (e == 0 .and. .not. job%leave_descendants) then
                limits = 0
                limits(3) = KILL_ON_CLOSE
                e = outcome(w_set_job(object, JOB_LIMITS, limits, 144_DW))
            end if
            if (e == 0) e = outcome(w_create_process(program, command, c_null_ptr, c_null_ptr, &
                merge(1_c_int, 0_c_int, n > 0), flags, environment_at, folder_at, startup, process))
        end if
        if (c_associated(startup%attributes)) call w_attributes_delete(startup%attributes)
        if (e == 0) then
            ! it runs only once it belongs to the job
            e = outcome(w_assign(object, process%process))
            if (e == 0) then
                resumed = w_resume(process%thread)
                if (resumed == -1) e = w_last_error()
            end if
            if (e /= 0) ok = w_end_process(process%process, STOPPED_CODE)
            call drop_handle(process%thread)
            if (e /= 0) call drop_handle(process%process)
        end if
        if (e /= 0) then
            call drop_handle(object)
            call clean_up()
            return
        end if
        run%handle = process%process
        run%alert = process%process
        run%group = object
        if (console /= 0) then
            run%terminal = console
            call term_end(console, after_programs=.true.)
            console = 0
        end if
        run%leave_descendants = job%leave_descendants
        if (own(1) /= 0) run%input%handle = own(1)
        if (own(2) /= 0) run%output%handle = own(2)
        if (own(3) /= 0) run%error%handle = own(3)
        own = 0
        call clean_up()

    contains

        subroutine clean_up()
            integer :: i
            if (console /= 0) call term_end(console, after_programs=.false.)
            if (given(3) == given(2)) given(3) = 0
            do i = 1, 3
                call drop_handle(own(i))
                call drop_handle(given(i))
            end do
        end subroutine clean_up

        subroutine lead(stream, slot, to_child)
            type(stream_t), intent(in) :: stream
            integer, intent(in) :: slot
            logical, intent(in) :: to_child
            integer(HND) :: h
            if (e /= 0) return
            select case (stream%kind)
            case (STREAM_PIPE)
                e = make_pipe(to_child, own(slot), given(slot))
            case (STREAM_FILE)
                if (stream%append) then
                    e = outcome(w_duplicate(THIS_PROCESS, int(stream%file%handle, HND), THIS_PROCESS, &
                        given(slot), APPEND_ONLY, 1_c_int, 0_DW))
                    if (e /= 0) given(slot) = 0
                else
                    e = outcome(w_seek(int(stream%file%handle, HND), 0_c_int64_t, c_null_ptr, 0_DW))
                    if (e == 0) e = passed_on(int(stream%file%handle, HND), given(slot))
                end if
            case (STREAM_OUTPUT)
                given(slot) = given(2)
            case (STREAM_SAME)
                h = w_standard_handle(-int(9 + slot, DW))
                ! a program with windows has no such streams
                if (h /= 0 .and. h /= INVALID) e = passed_on(h, given(slot))
            case default
                h = w_create_file(wide('NUL'), ior(GENERIC_READ, GENERIC_WRITE), SHARE_ALL, security_t(), &
                    OPEN_EXISTING, 0_DW, 0_HND)
                if (h == INVALID) then
                    e = w_last_error()
                else
                    given(slot) = h
                end if
            end select
        end subroutine lead
    end function jobs_start

    integer(c_int) function passed_on(handle, copy) result(e)
        integer(HND), intent(in) :: handle
        integer(HND), intent(out) :: copy
        e = outcome(w_duplicate(THIS_PROCESS, handle, THIS_PROCESS, copy, 0_DW, 1_c_int, 2_DW))
        if (e /= 0) copy = 0
    end function passed_on

    integer(c_int) function jobs_collect(run, ended) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(out) :: ended
        integer(c_int64_t) :: accounting(6), limits(18)
        integer(DW) :: state, code
        integer(c_int) :: ok
        integer :: k
        ended = .false.
        e = 0
        state = w_wait(int(run%handle, HND), 0_DW)
        if (state == -1) e = w_last_error()
        if (state /= 0) return
        if (.not. run%leave_descendants) then
            ! Files and ports of descendants are free only after their end.
            do k = 1, 10000
                accounting = 0
                ok = w_query_job(int(run%group, HND), JOB_ACCOUNTING, accounting, 48_DW, c_null_ptr)
                if (active(accounting(6)) == 0) exit
                if (k == 1) ok = w_end_job(int(run%group, HND), STOPPED_CODE)
                call w_sleep(1_DW)
            end do
        end if
        e = outcome(w_exit_code(int(run%handle, HND), code))
        if (e /= 0) return
        ended = .true.
        run%result%exit_code = code
        ! negative numbers name a crash
        run%result%stopped = code < 0 .or. (run%stopping .and. code == STOPPED_CODE)
        accounting = 0
        ok = w_query_job(int(run%group, HND), JOB_ACCOUNTING, accounting, 48_DW, c_null_ptr)
        run%result%cpu_time = (accounting(1) + accounting(2)) * 100
        limits = 0
        ok = w_query_job(int(run%group, HND), JOB_LIMITS, limits, 144_DW, c_null_ptr)
        run%result%peak_memory = max(limits(17), run%usage%peak_memory)
    end function jobs_collect

    pure integer function active(word)
        !! The number of running processes, before that of the ended ones.
        integer(c_int64_t), intent(in) :: word
        active = int(iand(word, 2147483647_c_int64_t))
    end function active

    integer(c_int) function jobs_stop(run, politely) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(in) :: politely
        e = outcome(w_end_job(int(run%group, HND), STOPPED_CODE))
    end function jobs_stop

    integer(c_int) function jobs_measure(run) result(e)
        type(program_t), intent(inout) :: run
        integer(c_int64_t) :: created, ended, system, user, transfers(12), limits(18)
        e = outcome(w_times(int(run%handle, HND), created, ended, system, user))
        if (e /= 0) return
        run%usage%user_time = user * 100
        transfers = 0
        e = outcome(w_query_job(int(run%group, HND), JOB_TRANSFERS, transfers, 96_DW, c_null_ptr))
        run%usage%written = transfers(11)
        limits = 0
        if (e == 0) e = outcome(w_query_job(int(run%group, HND), JOB_LIMITS, limits, 144_DW, c_null_ptr))
        run%usage%peak_memory = limits(18)
    end function jobs_measure

    integer(c_int) function jobs_replace(job) result(e)
        type(job_t), intent(in) :: job
        e = 50      ! ERROR_NOT_SUPPORTED
    end function jobs_replace

    integer(c_int) function jobs_hold(file) result(e)
        integer(int64), intent(in) :: file
        ! Windows ends the programs together with the caller.
        e = 0
    end function jobs_hold

    integer(c_int) function jobs_let_go(file) result(e)
        integer(int64), intent(in) :: file
        e = 0
    end function jobs_let_go

    integer(c_int) function jobs_resize(run, size) result(e)
        type(program_t), intent(in) :: run
        type(terminal_size_t), intent(in) :: size
        e = term_set_size(int(run%terminal, HND), size)
    end function jobs_resize

    subroutine jobs_release(run)
        type(program_t), intent(inout) :: run
        integer(HND) :: h
        if (run%terminal /= NO_HANDLE) call term_end(int(run%terminal, HND), after_programs=.false.)
        run%terminal = NO_HANDLE
        h = int(run%alert, HND)
        call drop_handle(h)
        h = int(run%group, HND)
        call drop_handle(h)
        run%alert = NO_HANDLE
        run%group = NO_HANDLE
    end subroutine jobs_release

    ! waiting

    subroutine report_end(context, timed_out) bind(C)
        !! Called by a thread of the system.
        type(c_ptr), value :: context
        integer(c_signed_char), value :: timed_out
        type(notice_t), pointer :: notice
        integer(c_int) :: ok
        call c_f_pointer(context, notice)
        notice%fired = 1
        ok = w_post(notice%port, 0_DW, 0_c_intptr_t, notice%token)
    end subroutine report_end

    integer(c_int) function queue_make(queue) result(e)
        type(queue_t), intent(inout) :: queue
        integer(HND) :: port
        e = 0
        port = w_port(INVALID, 0_HND, 0_c_intptr_t, 1_DW)
        if (port == 0) then
            e = w_last_error()
        else
            queue%handle = port
        end if
    end function queue_make

    integer(c_int) function queue_signal(queue) result(e)
        !! May be called by any thread.
        type(queue_t), intent(in) :: queue
        e = outcome(w_post(int(queue%handle, HND), 0_DW, KEY_WAKE, c_null_ptr))
    end function queue_signal

    integer(c_int) function queue_add(queue, index) result(e)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        type(operation_t), pointer :: op
        integer(HND) :: port, handle
        e = 0
        port = int(queue%handle, HND)
        if (queue%sources(index)%kind == SOURCE_FOLDER) then
            queue%sources(index)%folder = NO_HANDLE
            handle = w_create_file(wide(queue%sources(index)%root), LIST_FOLDER, SHARE_ALL, &
                security_t(inherit=0), OPEN_EXISTING, ior(OVERLAPPED, FOLDER_ITSELF), 0_HND)
            if (handle == INVALID) then
                e = w_last_error()
                return
            end if
            queue%sources(index)%handle = handle
        end if
        handle = int(queue%sources(index)%handle, HND)
        if (handle == NO_HANDLE) then
            e = ERR_INVALID_PARAMETER
            return
        end if
        allocate (op)
        queue%sources(index)%operation = c_loc(op%position)
        if (queue%sources(index)%kind == SOURCE_PROGRAM) then
            op%notice%port = port
            op%notice%token = c_loc(op%position)
            e = await(op, handle)
        else if (queue%sources(index)%kind == SOURCE_TERMINAL) then
            op%notice%port = port
            op%notice%token = c_loc(op%position)
            e = await(op, handle)
        else
            if (w_port(handle, port, 0_c_intptr_t, 0_DW) == 0) then
                e = w_last_error()
                if (e == ERR_INVALID_PARAMETER) e = 0       ! it belongs to a queue already
            end if
            if (e == 0) call begin(port, queue%sources(index), op)
        end if
        if (e /= 0) then
            deallocate (op)
            queue%sources(index)%operation = c_null_ptr
            if (queue%sources(index)%kind == SOURCE_FOLDER) call drop_handle(handle)
        end if
    end function queue_add

    integer(c_int) function await(op, handle) result(e)
        !! Lets a thread of the system report once that the handle is ready.
        type(operation_t), pointer, intent(in) :: op
        integer(HND), intent(in) :: handle
        integer(c_int) :: ok
        if (op%wait /= 0) ok = w_unregister(op%wait, INVALID)
        op%wait = 0
        op%notice%fired = 0
        e = outcome(w_register(op%wait, handle, c_funloc(report_end), c_loc(op%notice), -1_DW, 8_DW))
        if (e /= 0) op%wait = 0
    end function await

    subroutine begin(port, source, op)
        !! The next operation. If it cannot begin, its end is reported too.
        integer(HND), intent(in) :: port
        type(source_t), intent(in) :: source
        type(operation_t), pointer, intent(in) :: op
        integer(c_int) :: ok
        integer(int64) :: n, i
        op%position = overlapped_t()
        op%error = 0
        if (source%kind == SOURCE_ACCEPT) then
            op%error = net_accept_begin(source%handle, op%accepted, c_loc(op%buffer), c_loc(op%position))
            if (op%error /= 0) ok = w_post(port, 0_DW, 0_c_intptr_t, c_loc(op%position))
            return
        end if
        if (source%kind == SOURCE_FOLDER) then
            ok = w_read_changes(int(source%handle, HND), c_loc(op%buffer), int(BLOCK, DW), &
                merge(1_c_int, 0_c_int, source%below), &
                merge(ior(NAME_SIZE_TIME, ATTRIBUTES_SECURITY), NAME_SIZE_TIME, source%attributes), c_null_ptr, c_loc(op%position), c_null_ptr)
        else if (source%kind == SOURCE_READ) then
            ok = w_read(int(source%handle, HND), c_loc(op%buffer), int(BLOCK, DW), c_null_ptr, c_loc(op%position))
        else
            n = min(len(source%text, int64) - source%done, int(BLOCK, int64))
            if (n == 0) then
                ! an empty write would look like the end to a reader
                ok = w_post(port, 0_DW, 0_c_intptr_t, c_loc(op%position))
                return
            end if
            do i = 1, n
                op%buffer(i) = source%text(source%done + i:source%done + i)
            end do
            ok = w_write(int(source%handle, HND), c_loc(op%buffer), int(n, DW), c_null_ptr, c_loc(op%position))
        end if
        if (ok /= 0) return
        op%error = w_last_error()
        if (op%error == ERR_PENDING) then
            op%error = 0
        else
            ok = w_post(port, 0_DW, 0_c_intptr_t, c_loc(op%position))
        end if
    end subroutine begin

    integer(c_int) function own_input(buffer, limit, got) result(e)
        !! Bytes from standard input, 0 at its end, -1 if a pipe has none now.
        !! Files and consoles make the caller wait.
        character(kind=c_char), intent(inout), target, contiguous :: buffer(:)
        integer(int64), intent(in) :: limit
        integer(int64), intent(out) :: got
        integer(DW), parameter :: PIPE = 3
        integer(HND) :: h
        integer(DW), target :: count
        integer(DW) :: available
        got = -1
        count = 0
        h = w_standard_handle(-10_DW)
        e = 0
        if (w_file_type(h) == PIPE) then
            e = outcome(w_peek(h, c_null_ptr, 0_DW, c_null_ptr, available, c_null_ptr))
            if (e == 0 .and. available == 0) then
                if (limit /= 0) call w_sleep(1_DW)
                return
            end if
        end if
        if (e == 0) e = outcome(w_read(h, c_loc(buffer), size(buffer, kind=DW), c_loc(count), c_null_ptr))
        if (e == ERR_BROKEN_PIPE) e = 0
        if (e == 0) got = count
    end function own_input

    integer(c_int) function queue_take(queue, limit, event) result(e)
        !! One completed operation, EVENT_NONE after `limit` nanoseconds or
        !! earlier.
        type(queue_t), intent(inout) :: queue
        integer(int64), intent(in) :: limit
        type(event_t), intent(inout) :: event
        type(operation_t), pointer :: op
        type(c_ptr) :: token
        integer(DW) :: bytes, ms, error
        integer(c_intptr_t) :: key
        integer(HND) :: handle
        integer(c_int) :: ok
        logical :: resized
        integer :: k, i
        e = 0
        ms = int(min((limit + 999999) / 1000000, 2147483646_int64), DW)
        if (limit < 0) ms = -1
        ok = w_next(int(queue%handle, HND), bytes, key, token, ms)
        error = 0
        if (ok == 0) error = w_last_error()
        if (.not. c_associated(token)) then
            if (ok /= 0 .and. key == KEY_WAKE) then
                event%kind = EVENT_WOKEN
            else if (ok == 0 .and. error /= 258) then
                e = error
            end if
            return
        end if
        do k = 1, queue%n
            if (c_associated(queue%sources(k)%operation, token)) exit
        end do
        if (k > queue%n) then
            call forget(queue, token)
            return
        end if
        call c_f_pointer(token, op)
        if (op%error /= 0) error = op%error
        event%tag = queue%sources(k)%tag
        select case (queue%sources(k)%kind)
        case (SOURCE_PROGRAM)
            event%kind = EVENT_ENDED
        case (SOURCE_TERMINAL)
            resized = .false.
            error = term_take(queue%sources(k)%handle, event%text, resized)
            if (error == 0) error = await(op, int(queue%sources(k)%handle, HND))
            if (error == 0) then
                if (len(event%text) > 0) event%kind = EVENT_DATA
                if (resized) event%kind = EVENT_RESIZED
                return
            end if
            event%kind = EVENT_CLOSED
        case (SOURCE_FOLDER)
            if (error == 0 .or. error == ERR_TOO_MANY_CHANGES) then
                if (error == 0 .and. bytes > 0) then
                    call report_changes(queue, k, op%buffer)
                else
                    call queue_report(queue, k, EVENT_RESCAN, '')
                end if
                call begin(int(queue%handle, HND), queue%sources(k), op)
                return
            end if
            event%kind = EVENT_CLOSED
            handle = int(queue%sources(k)%handle, HND)
            call drop_handle(handle)
            if (error == ERR_ACCESS_DENIED) error = 0       ! the folder was removed
        case (SOURCE_ACCEPT)
            if (error == 0) error = net_accept_end(queue%sources(k)%handle, op%accepted)
            if (error == 0) then
                event%connection%handle = op%accepted
                op%accepted = NO_HANDLE
            end if
            if (op%accepted /= NO_HANDLE) ok = net_close(op%accepted)
            op%accepted = NO_HANDLE
            call begin(int(queue%handle, HND), queue%sources(k), op)
            if (error == ERR_GIVEN_UP) return       ! the other side
            event%kind = EVENT_CONNECTED
            event%status%system_error = error
            return
        case (SOURCE_READ)
            if (error == 0 .and. .not. (queue%sources(k)%network .and. bytes == 0)) then
                if (bytes > 0) then
                    event%kind = EVENT_DATA
                    allocate (character(len=bytes) :: event%text)
                    do i = 1, bytes
                        event%text(i:i) = op%buffer(i)
                    end do
                end if
                call begin(int(queue%handle, HND), queue%sources(k), op)
                return
            end if
            event%kind = EVENT_CLOSED
        case (SOURCE_WRITE)
            if (error == 0) then
                queue%sources(k)%done = queue%sources(k)%done + bytes
                if (queue%sources(k)%done < len(queue%sources(k)%text, int64)) then
                    call begin(int(queue%handle, HND), queue%sources(k), op)
                    return
                end if
                event%kind = EVENT_WRITTEN
            else
                event%kind = EVENT_CLOSED
            end if
        end select
        if (error /= 0 .and. all(error /= [ERR_BROKEN_PIPE, ERR_NO_DATA, ERR_NOT_CONNECTED, ERR_ABORTED])) &
            event%status%system_error = error
        if (op%wait /= 0) ok = w_unregister(op%wait, INVALID)
        deallocate (op)
        call remove(queue, k)
    end function queue_take

    subroutine report_changes(queue, index, buffer)
        !! A record has the distance to the next, the action, the length of the
        !! name in bytes and the name.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        character(kind=c_char), intent(in) :: buffer(:)
        integer(DW) :: head(3)
        integer(WC), allocatable :: letters(:)
        character(len=:), allocatable :: name
        type(file_info_t) :: info
        type(folder_t) :: root
        integer :: at, k
        root%path = queue%sources(index)%root
        at = 0
        do
            head = transfer(buffer(at + 1:at + 12), head)
            allocate (letters(head(3) / 2))
            letters = transfer(buffer(at + 13:at + 12 + head(3)), letters)
            call narrow(letters, name)
            deallocate (letters)
            do k = 1, len(name)
                if (name(k:k) == '\') name(k:k) = '/'
            end do
            select case (head(2))
            case (2, 4)
                call queue_report(queue, index, EVENT_REMOVED, name)
            case default
                if (host_info(name, .false., info, root) /= 0) info%kind = 0
                ! a folder counts as modified (3) whenever something in it changes
                if (head(2) /= 3 .or. info%kind /= KIND_FOLDER) &
                    call queue_report(queue, index, EVENT_CHANGED, name, entry=info%kind)
            end select
            if (head(1) == 0) exit
            at = at + head(1)
        end do
    end subroutine report_changes

    subroutine remove(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        queue%sources(index:queue%n - 1) = queue%sources(index + 1:queue%n)
        queue%n = queue%n - 1
    end subroutine remove

    subroutine queue_drop(queue, index)
        !! The system may still use the memory of the operation, so it is kept
        !! until its end has arrived.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        type(source_t), allocatable :: grown(:)
        type(operation_t), pointer :: op
        integer(HND) :: handle
        integer(c_int) :: ok
        call c_f_pointer(queue%sources(index)%operation, op)
        if (op%wait /= 0) then
            ok = w_unregister(op%wait, INVALID)     ! waits for a running report
            op%wait = 0
            if (op%notice%fired == 0) then
                deallocate (op)
                call remove(queue, index)
                return
            end if
        else
            ok = w_cancel(int(queue%sources(index)%handle, HND), queue%sources(index)%operation)
            if (queue%sources(index)%kind == SOURCE_FOLDER) then
                handle = int(queue%sources(index)%handle, HND)
                call drop_handle(handle)
            end if
        end if
        if (queue%n_retired == size(queue%retired)) then
            allocate (grown(2 * queue%n_retired + 4))
            grown(1:queue%n_retired) = queue%retired(1:queue%n_retired)
            call move_alloc(grown, queue%retired)
        end if
        queue%n_retired = queue%n_retired + 1
        queue%retired(queue%n_retired)%operation = queue%sources(index)%operation
        call remove(queue, index)
    end subroutine queue_drop

    subroutine forget(queue, token)
        type(queue_t), intent(inout) :: queue
        type(c_ptr), intent(in) :: token
        type(operation_t), pointer :: op
        integer(c_int) :: ok
        integer :: k
        do k = 1, queue%n_retired
            if (.not. c_associated(queue%retired(k)%operation, token)) cycle
            call c_f_pointer(token, op)
            if (op%accepted /= NO_HANDLE) ok = net_close(op%accepted)
            deallocate (op)
            queue%retired(k) = queue%retired(queue%n_retired)
            queue%n_retired = queue%n_retired - 1
            return
        end do
    end subroutine forget

    subroutine queue_destroy(queue)
        type(queue_t), intent(inout) :: queue
        type(c_ptr) :: token
        integer(DW) :: bytes
        integer(c_intptr_t) :: key
        integer(HND) :: port
        integer(c_int) :: ok
        if (queue%handle == NO_HANDLE) return
        do while (queue%n > 0)
            call queue_drop(queue, queue%n)
        end do
        do while (queue%n_retired > 0)
            ok = w_next(int(queue%handle, HND), bytes, key, token, 5000_DW)
            if (c_associated(token)) then
                call forget(queue, token)
            else if (ok == 0) then
                exit        ! memory that may be in use is not given back
            end if
        end do
        port = int(queue%handle, HND)
        call drop_handle(port)
    end subroutine queue_destroy
#endif
end module fortstd_program_windows
