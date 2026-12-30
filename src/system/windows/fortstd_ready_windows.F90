module fortstd_ready_windows
#ifdef FORTSTD_WINDOWS
    !! Many connections at one place on Windows. The driver behind all sockets,
    !! AFD, tells a completion port once that a socket is ready, which is how
    !! `select` works inside. So each source is asked for again before the next
    !! wait. Each function returns 0, the error number of the system or one of
    !! NET_...
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_map, only: int_map_t
    use fortstd_network_windows, only: load, s_control_block, s_error
    use fortstd_ready_types
    use fortstd_system, only: time_steady
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: ready_make, ready_put, ready_drop, ready_take, ready_signal, ready_destroy

    integer, parameter :: DW = c_int32_t, HND = c_intptr_t, MOST_AT_ONCE = 256
    integer(HND), parameter :: INVALID = -1
    integer(DW), parameter :: SYNCHRONIZE = int(z'100000', DW), SHARE_READ_WRITE = 3, OPEN_EXISTING = 1
    integer(DW), parameter :: SIO_BASE_HANDLE = int(z'48000022', DW), IOCTL_POLL = int(z'12024', DW)
    integer(DW), parameter :: WAIT_TIMEOUT = 258, PENDING = 259, SKIP_EVENT = 2, FOREVER = -1
    integer(DW), parameter :: CAN_RECEIVE = 1, CAN_SEND = 4, OTHER_FINISHED = 8, BROKEN = 16, CLOSED_HERE = 32, &
        CAN_ACCEPT = 128, NOT_CONNECTED = 256
    integer(HND), parameter :: BELL_KEY = 1

    type, bind(C) :: poll_t
        !! AFD_POLL_INFO for one socket.
        integer(c_int64_t) :: timeout = huge(1_c_int64_t)
        integer(DW) :: count = 1, exclusive = 0
        integer(HND) :: socket = 0
        integer(DW) :: events = 0, outcome = 0
    end type poll_t

    type, bind(C) :: outcome_t
        !! IO_STATUS_BLOCK
        integer(HND) :: outcome = 0, information = 0
    end type outcome_t

    type :: source_t
        type(outcome_t) :: outcome          ! first, so that its address is that of the source
        type(poll_t) :: poll
        integer(int64) :: handle = NO_HANDLE, tag = 0
        integer(HND) :: base = 0
        logical :: reads = .false., writes = .false.
        logical :: is_asked = .false.       ! the system may still write to it
        logical :: is_dropped = .false., is_waiting = .false.
        type(source_t), pointer :: next => null()
    end type source_t

    type :: slot_t
        type(source_t), pointer :: source => null()
    end type slot_t

    type :: sources_t
        integer(HND) :: device = 0
        type(int_map_t) :: places           ! handle to slot, 0 after its removal
        type(slot_t), allocatable :: slots(:)
        integer(int64), allocatable :: free(:)
        integer :: n = 0, n_free = 0
        type(source_t), pointer :: waiting => null()    ! to be asked for
        integer :: n_asked = 0
    end type sources_t

    type, bind(C) :: entry_t
        !! OVERLAPPED_ENTRY
        integer(HND) :: key = 0
        type(c_ptr) :: source = c_null_ptr
        integer(HND) :: internal = 0
        integer(DW) :: bytes = 0, pad = 0
    end type entry_t

    type, bind(C) :: name_t
        !! UNICODE_STRING
        integer(c_int16_t) :: length = 0, room = 0
        integer(DW) :: pad = 0
        type(c_ptr) :: text = c_null_ptr
    end type name_t

    type, bind(C) :: attributes_t
        !! OBJECT_ATTRIBUTES
        integer(DW) :: length = 48, pad = 0
        integer(HND) :: root = 0
        type(c_ptr) :: name = c_null_ptr
        integer(DW) :: attributes = 0, pad_2 = 0
        type(c_ptr) :: security = c_null_ptr, quality = c_null_ptr
    end type attributes_t

    abstract interface
        integer(DW) function create_i(h, access, attributes, outcome, size, kind, share, how, options, extra, &
                n_extra) bind(C)
            import :: DW, HND, attributes_t, outcome_t, c_ptr
            integer(HND), intent(out) :: h
            integer(DW), value :: access, kind, share, how, options, n_extra
            type(attributes_t), intent(in) :: attributes
            type(outcome_t), intent(out) :: outcome
            type(c_ptr), value :: size, extra
        end function create_i

        integer(DW) function control_i(h, event, routine, context, outcome, command, input, n_input, output, &
                n_output) bind(C)
            import :: DW, HND, c_ptr
            integer(HND), value :: h, event
            type(c_ptr), value :: routine, context, outcome, input, output
            integer(DW), value :: command, n_input, n_output
        end function control_i

        integer(DW) function cancel_i(h, which, outcome) bind(C)
            import :: DW, HND, c_ptr, outcome_t
            integer(HND), value :: h
            type(c_ptr), value :: which
            type(outcome_t), intent(out) :: outcome
        end function cancel_i

        integer(DW) function translate_i(outcome) bind(C)
            import :: DW
            integer(DW), value :: outcome
        end function translate_i
    end interface

    interface
        function w_library(name) bind(C, name='GetModuleHandleA') result(h)
            import :: c_char, HND
            character(kind=c_char), intent(in) :: name(*)
            integer(HND) :: h
        end function w_library

        function w_address(library, name) bind(C, name='GetProcAddress') result(address)
            import :: c_char, HND, c_funptr
            integer(HND), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function w_address

        function w_port(file, port, key, threads) bind(C, name='CreateIoCompletionPort') result(h)
            import :: HND, DW
            integer(HND), value :: file, port, key
            integer(DW), value :: threads
            integer(HND) :: h
        end function w_port

        function w_mode(h, flags) bind(C, name='SetFileCompletionNotificationModes') result(ok)
            import :: HND, c_int, c_signed_char
            integer(HND), value :: h
            integer(c_signed_char), value :: flags
            integer(c_int) :: ok
        end function w_mode

        function w_take(port, entries, room, count, ms, alertable) bind(C, name='GetQueuedCompletionStatusEx') &
                result(ok)
            import :: HND, DW, c_int, entry_t
            integer(HND), value :: port
            type(entry_t), intent(inout) :: entries(*)
            integer(DW), value :: room, ms
            integer(DW), intent(out) :: count
            integer(c_int), value :: alertable
            integer(c_int) :: ok
        end function w_take

        function w_post(port, bytes, key, token) bind(C, name='PostQueuedCompletionStatus') result(ok)
            import :: HND, DW, c_int, c_ptr
            integer(HND), value :: port, key
            integer(DW), value :: bytes
            type(c_ptr), value :: token
            integer(c_int) :: ok
        end function w_post

        function w_close(h) bind(C, name='CloseHandle') result(ok)
            import :: HND, c_int
            integer(HND), value :: h
            integer(c_int) :: ok
        end function w_close

        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error
    end interface

    procedure(create_i), pointer, save :: n_create => null()
    procedure(control_i), pointer, save :: n_control => null()
    procedure(cancel_i), pointer, save :: n_cancel => null()
    procedure(translate_i), pointer, save :: n_translate => null()

contains

    integer(c_int) function ready_make(ready) result(e)
        type(ready_t), intent(inout) :: ready
        type(sources_t), pointer :: sources
        integer(HND) :: port, library
        e = load()
        if (e /= 0) return
        library = w_library('ntdll.dll' // c_null_char)
        call c_f_procpointer(w_address(library, 'NtCreateFile' // c_null_char), n_create)
        call c_f_procpointer(w_address(library, 'NtDeviceIoControlFile' // c_null_char), n_control)
        call c_f_procpointer(w_address(library, 'NtCancelIoFileEx' // c_null_char), n_cancel)
        call c_f_procpointer(w_address(library, 'RtlNtStatusToDosError' // c_null_char), n_translate)
        port = w_port(INVALID, 0_HND, 0_HND, 0_DW)
        if (port == 0) then
            e = w_last_error()
            return
        end if
        ready%handle = port
        allocate (sources)
        allocate (sources%slots(64), sources%free(64))
        ready%sources = c_loc(sources)
        e = open_device(sources%device)
        if (e /= 0) return
        if (w_port(sources%device, port, 0_HND, 0_DW) == 0) e = w_last_error()
        if (e == 0 .and. w_mode(sources%device, int(SKIP_EVENT, c_signed_char)) == 0) e = w_last_error()
    end function ready_make

    integer(c_int) function open_device(h) result(e)
        integer(HND), intent(out) :: h
        character(len=*), parameter :: NAME = '\Device\Afd\fortstd'
        integer(c_int16_t), target :: wide(len(NAME))
        type(name_t), target :: record
        type(attributes_t) :: attributes
        type(outcome_t) :: outcome
        integer :: k
        do k = 1, len(NAME)
            wide(k) = int(iachar(NAME(k:k)), c_int16_t)
        end do
        record = name_t(length=int(2 * size(wide), c_int16_t), room=int(2 * size(wide), c_int16_t), &
            text=c_loc(wide))
        attributes%name = c_loc(record)
        h = 0
        e = translated(n_create(h, SYNCHRONIZE, attributes, outcome, c_null_ptr, 0_DW, SHARE_READ_WRITE, &
            OPEN_EXISTING, 0_DW, c_null_ptr, 0_DW))
    end function open_device

    integer(c_int) function translated(outcome) result(e)
        integer(DW), intent(in) :: outcome
        e = 0
        if (outcome /= 0) e = n_translate(outcome)
    end function translated

    integer(c_int) function ready_signal(ready) result(e)
        type(ready_t), intent(in) :: ready
        e = 0
        if (w_post(int(ready%handle, HND), 0_DW, BELL_KEY, c_null_ptr) == 0) e = w_last_error()
    end function ready_signal

    integer(c_int) function ready_put(ready, handle, tag, reads, writes, is_new) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle, tag
        logical, intent(in) :: reads, writes, is_new
        type(sources_t), pointer :: sources
        type(source_t), pointer :: source
        associate (unused => is_new); end associate
        call c_f_pointer(ready%sources, sources)
        e = 0
        source => source_of(sources, handle)
        if (.not. associated(source)) e = enter(sources, handle, source)
        if (e /= 0) return
        source%tag = tag
        source%reads = reads
        source%writes = writes
        if (source%is_asked) then
            ! the answer to the former question then comes at once
            if (source%poll%events /= wanted(source)) call cancel(sources, source)
        else
            call line_up(sources, source)
        end if
    end function ready_put

    integer(c_int) function enter(sources, handle, source) result(e)
        type(sources_t), intent(inout) :: sources
        integer(int64), intent(in) :: handle
        type(source_t), pointer, intent(out) :: source
        type(slot_t), allocatable :: grown(:)
        integer(int64), allocatable :: more(:)
        integer(HND), target :: base
        integer(DW) :: got
        integer :: place
        e = 0
        source => null()
        ! drivers of others may stand above the socket
        if (s_control_block(int(handle, HND), SIO_BASE_HANDLE, c_null_ptr, 0_DW, c_loc(base), 8_DW, got, &
            c_null_ptr, c_null_ptr) /= 0) then
            e = s_error()
            return
        end if
        if (sources%n_free > 0) then
            place = int(sources%free(sources%n_free))
            sources%n_free = sources%n_free - 1
        else
            if (sources%n == size(sources%slots)) then
                allocate (grown(2 * sources%n), more(2 * sources%n))
                grown(:sources%n) = sources%slots
                more(:sources%n) = sources%free
                call move_alloc(grown, sources%slots)
                call move_alloc(more, sources%free)
            end if
            sources%n = sources%n + 1
            place = sources%n
        end if
        allocate (source)
        source%handle = handle
        source%base = base
        sources%slots(place)%source => source
        call sources%places%set(handle, int(place, int64))
    end function enter

    function source_of(sources, handle, place) result(source)
        type(sources_t), intent(in) :: sources
        integer(int64), intent(in) :: handle
        integer(int64), intent(out), optional :: place
        type(source_t), pointer :: source
        integer(int64) :: at
        source => null()
        at = 0
        if (.not. sources%places%get(handle, at)) at = 0
        if (present(place)) place = at
        if (at > 0) source => sources%slots(at)%source
    end function source_of

    integer(c_int) function ready_drop(ready, handle) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle
        type(sources_t), pointer :: sources
        type(source_t), pointer :: source
        integer(int64) :: place
        call c_f_pointer(ready%sources, sources)
        e = 0
        source => source_of(sources, handle, place)
        if (.not. associated(source)) return
        sources%slots(place)%source => null()
        sources%n_free = sources%n_free + 1
        sources%free(sources%n_free) = place
        call sources%places%set(handle, 0_int64)
        source%is_dropped = .true.
        if (source%is_asked) then
            call cancel(sources, source)
        else if (.not. source%is_waiting) then
            deallocate (source)
        end if
    end function ready_drop

    subroutine cancel(sources, source)
        type(sources_t), intent(in) :: sources
        type(source_t), pointer, intent(in) :: source
        type(outcome_t) :: outcome
        integer(DW) :: ignored
        ignored = n_cancel(sources%device, c_loc(source%outcome), outcome)
    end subroutine cancel

    subroutine line_up(sources, source)
        type(sources_t), intent(inout) :: sources
        type(source_t), pointer, intent(in) :: source
        if (source%is_waiting) return
        source%is_waiting = .true.
        source%next => sources%waiting
        sources%waiting => source
    end subroutine line_up

    pure integer(DW) function wanted(source)
        type(source_t), intent(in) :: source
        wanted = ior(BROKEN, ior(CLOSED_HERE, NOT_CONNECTED))
        if (source%reads) wanted = ior(wanted, ior(CAN_RECEIVE, ior(CAN_ACCEPT, OTHER_FINISHED)))
        if (source%writes) wanted = ior(wanted, CAN_SEND)
    end function wanted

    integer(c_int) function ask_for_all(sources) result(e)
        type(sources_t), intent(inout) :: sources
        type(source_t), pointer :: source, next
        integer(DW) :: outcome
        e = 0
        source => sources%waiting
        sources%waiting => null()
        do while (associated(source))
            next => source%next
            source%is_waiting = .false.
            if (source%is_dropped) then
                deallocate (source)
            else
                source%poll = poll_t(socket=source%base, events=wanted(source))
                source%outcome = outcome_t(outcome=PENDING)
                outcome = n_control(sources%device, 0_HND, c_null_ptr, c_loc(source%outcome), &
                    c_loc(source%outcome), IOCTL_POLL, c_loc(source%poll), int(c_sizeof(source%poll), DW), &
                    c_loc(source%poll), int(c_sizeof(source%poll), DW))
                if (outcome == 0 .or. outcome == PENDING) then
                    source%is_asked = .true.
                    sources%n_asked = sources%n_asked + 1
                else
                    e = translated(outcome)
                end if
            end if
            source => next
        end do
    end function ask_for_all

    integer(c_int) function ready_take(ready, events, n, deadline) result(e)
        type(ready_t), intent(in) :: ready
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(out) :: n
        integer(int64), intent(in) :: deadline
        type(entry_t) :: entries(MOST_AT_ONCE)
        type(sources_t), pointer :: sources
        integer(DW) :: count, ms
        integer :: k
        logical :: is_woken
        call c_f_pointer(ready%sources, sources)
        n = 0
        is_woken = .false.
        do while (n == 0 .and. .not. is_woken)
            ! answers to former questions come too, and are not worth a return
            e = ask_for_all(sources)
            if (e /= 0) return
            ms = FOREVER
            if (deadline >= 0) ms = int(min((max(0_int64, deadline - time_steady()) + 999999) / 1000000, &
                2147483646_int64), DW)
            if (w_take(int(ready%handle, HND), entries, int(min(size(events), MOST_AT_ONCE), DW), count, ms, &
                0_c_int) == 0) then
                e = w_last_error()
                if (e == WAIT_TIMEOUT) e = 0
                return
            end if
            do k = 1, count
                if (entries(k)%key == BELL_KEY) then
                    is_woken = .true.
                else
                    call take_answer(sources, entries(k)%source, events, n)
                end if
            end do
        end do
    end function ready_take

    subroutine take_answer(sources, address, events, n)
        type(sources_t), intent(inout) :: sources
        type(c_ptr), intent(in) :: address
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(inout) :: n
        type(source_t), pointer :: source
        call c_f_pointer(address, source)
        source%is_asked = .false.
        sources%n_asked = sources%n_asked - 1
        if (source%is_dropped) then
            deallocate (source)
            return
        end if
        call line_up(sources, source)
        if (source%outcome%outcome == 0 .and. source%poll%count > 0) call tell(source, events, n)
    end subroutine take_answer

    subroutine tell(source, events, n)
        type(source_t), intent(in) :: source
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(inout) :: n
        integer(DW) :: found
        found = source%poll%events
        associate (event => events(n + 1))
            event%tag = source%tag
            event%has_ended = iand(found, ior(BROKEN, ior(CLOSED_HERE, NOT_CONNECTED))) /= 0
            event%can_read = event%has_ended .or. &
                (source%reads .and. iand(found, ior(CAN_RECEIVE, ior(CAN_ACCEPT, OTHER_FINISHED))) /= 0)
            event%can_write = event%has_ended .or. (source%writes .and. iand(found, CAN_SEND) /= 0)
            ! it may answer a question from before the last change
            if (event%can_read .or. event%can_write) n = n + 1
        end associate
    end subroutine tell

    subroutine ready_destroy(ready)
        type(ready_t), intent(inout) :: ready
        type(sources_t), pointer :: sources
        type(ready_event_t) :: events(MOST_AT_ONCE)
        integer(c_int) :: ignored
        integer(int64) :: deadline
        integer :: k, n
        if (c_associated(ready%sources)) then
            call c_f_pointer(ready%sources, sources)
            do k = 1, sources%n
                if (associated(sources%slots(k)%source)) ignored = ready_drop(ready, sources%slots(k)%source%handle)
            end do
            ! the system writes to the sources until it has given them back
            ignored = ready_take(ready, events, n, time_steady())
            deadline = time_steady() + 1000000000_int64
            do while (sources%n_asked > 0 .and. time_steady() < deadline)
                ignored = ready_take(ready, events, n, time_steady() + 1000000_int64)
            end do
            if (sources%device /= 0) ignored = w_close(sources%device)
            if (sources%n_asked == 0) deallocate (sources)
        end if
        if (ready%handle /= NO_HANDLE) ignored = w_close(int(ready%handle, HND))
        ready = ready_t()
    end subroutine ready_destroy
#endif
end module fortstd_ready_windows
