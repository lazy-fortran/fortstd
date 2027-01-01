module fortstd_program_fortos
#ifdef FORTSTD_FORTOS
    !! Programs beside this one and waiting on FortOS (kernel operations 42 to
    !! 44, 50 to 53 and 59). A started program gets the rights of this one,
    !! except the network card. It has no environment and no working folder.
    use iso_c_binding, only: c_int, c_char, c_loc
    use iso_fortran_env, only: int64
    use fortstd_program_types
    use fortstd_string, only: string_list_t
    use fortstd_files_fortos, only: host_open, host_handle_info, host_read, memory_of_stored, close_stored
    use fortstd_system_types, only: NO_HANDLE, OPEN_READ, MUST_EXIST, file_info_t
    use fortstd_terminal_types, only: terminal_size_t
    use fortstd_wait_fortos, only: system_call, wait_add, wait_drop, wait_drop_all, wait_among, sleep_fortos, &
        ITEM_READ, ITEM_PROGRAM
    implicit none
    private

    public :: jobs_start, jobs_collect, jobs_stop, jobs_release, jobs_measure, jobs_hold, jobs_let_go, &
        jobs_environment, jobs_replace, jobs_resize
    public :: queue_make, queue_add, queue_take, queue_drop, queue_destroy, queue_signal
    public :: own_input

    ! The error numbers are those of Linux, where one says the same
    integer(c_int), parameter :: MISSING = 1, NOT_FOUND = 2, TOO_LONG = 7, INVALID = 22, NO_ROOM = 23

    character(*), parameter :: PROGRAMS = '/opt/fortos/bin/'
    integer, parameter :: NAME_LENGTH = 60, WORDS_LENGTH = 600
    integer(int64), parameter :: PROCESSES = 5, CONSOLE = 1
    integer(int64), parameter :: RIGHT_CONSOLE = 1, RIGHT_STORE = 4, RIGHT_START = 8
    integer(int64), parameter :: NO_LIMIT = 2000000000_int64            ! of processor time, in ticks
    integer(int64), parameter :: OWN_STREAM = -1                        ! as a length: the stream of this program
    integer(int64), parameter :: MEMORY = 268435456_int64
    integer(int64), parameter :: PART = 65536, TICK = 10000000_int64
    integer(int64), parameter :: STILL_RUNS = -2
    integer(int64), parameter :: FULL = -2, NOTHING_THERE = -2          ! answers of a queue without waiting
    integer(int64), parameter :: MAY_READ = 1, MAY_WRITE = 2, AT_ONCE = 1
    integer, parameter :: MOST_QUEUES = 32

    logical, save :: is_used(MOST_QUEUES) = .false., is_woken(MOST_QUEUES) = .false.

    type, bind(c) :: request_t
        integer(int64) :: number(11)
        character(kind=c_char) :: name(NAME_LENGTH), words(WORDS_LENGTH)
    end type request_t

contains

    subroutine jobs_environment(list)
        type(string_list_t), intent(out) :: list
    end subroutine jobs_environment

    ! ------ Programs

    integer(c_int) function jobs_start(job, run) result(e)
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        type(request_t), target :: request
        integer(int64), target :: written
        character(kind=c_char), allocatable, target :: code(:)
        integer(int64) :: theirs(3), process, length, memory
        integer :: k, first
        first = index(job%program, '/', back=.true.) + 1
        e = INVALID
        if (len(job%program) - first >= NAME_LENGTH) return
        if (any([job%input%kind, job%output%kind, job%error%kind] == STREAM_FILE)) return
        request%name = ' '
        do k = first, len(job%program)
            request%name(k - first + 1) = job%program(k:k)
        end do
        call put_words(job%arguments, request%words, e)
        if (e /= 0) return
        call find_code(job%program, code, length, memory, e)
        if (e /= 0) return
        call open_streams(job, run, theirs, e)
        if (e == 0) then
            request%number = 0
            if (allocated(code)) request%number(1) = transfer(c_loc(code), 0_int64)
            if (memory > 0) request%number(1) = memory
            request%number(2) = length
            request%number(3) = transfer(c_loc(request), 0_int64)       ! nothing, but at an address
            if (job%input%kind == STREAM_SAME) request%number(4) = OWN_STREAM
            request%number(5) = request%number(3)
            if (job%output%kind /= STREAM_NOTHING .or. allocated(job%new_terminal)) request%number(6) = OWN_STREAM
            request%number(7) = transfer(c_loc(written), 0_int64)
            request%number(8) = RIGHT_STORE + RIGHT_START
            if (job%input%kind == STREAM_SAME) request%number(8) = request%number(8) + RIGHT_CONSOLE
            request%number(9) = NO_LIMIT
            request%number(10) = MEMORY
            request%number(11) = theirs(1) + ishft(theirs(2), 8) + ishft(theirs(3), 16)
            process = system_call(42, PROCESSES, request%number(3))
            if (process <= 0) e = NOT_FOUND
        end if
        call close_all([theirs, memory])
        if (e /= 0) then
            call close_all([run%input%handle, run%output%handle, run%error%handle])
            run%input = pipe_t()
            run%output = pipe_t()
            run%error = pipe_t()
            return
        end if
        run%handle = process
        run%alert = process
    end function jobs_start

    subroutine find_code(name, code, length, memory, e)
        !! A name without a folder is a program of `PROGRAMS`, else one of the
        !! kernel, whose bytes are there already. The kernel takes the program
        !! from the memory that the store shares, or from our own.
        character(*), intent(in) :: name
        character(kind=c_char), allocatable, intent(out) :: code(:)
        integer(int64), intent(out) :: length, memory
        integer(c_int), intent(out) :: e
        type(file_info_t) :: info
        integer(int64) :: handle, done, got
        integer(c_int) :: ignored
        logical :: is_name
        length = 0
        memory = 0
        is_name = index(name, '/') == 0
        if (is_name) e = host_open(PROGRAMS // name, OPEN_READ, MUST_EXIST, 0, handle)
        if (is_name .and. e /= 0) e = 0
        if (is_name .and. handle == NO_HANDLE) return
        if (.not. is_name) e = host_open(name, OPEN_READ, MUST_EXIST, 0, handle)
        if (e /= 0) return
        e = host_handle_info(handle, info)
        if (e == 0) length = info%size
        if (e == 0) memory = memory_of_stored(handle, length)
        if (memory == 0) allocate (code(length))
        done = 0
        do while (e == 0 .and. memory == 0 .and. done < length)
            e = host_read(handle, done, code(done + 1:), length - done, got)
            if (e == 0 .and. got == 0) e = INVALID
            done = done + got
        end do
        ignored = close_stored(handle)
    end subroutine find_code

    subroutine put_words(arguments, words, e)
        !! The kernel passes one text on, which the program splits at its blanks.
        type(string_list_t), intent(in) :: arguments
        character(kind=c_char), intent(out) :: words(WORDS_LENGTH)
        integer(c_int), intent(out) :: e
        integer :: i, k, n
        words = ' '
        n = 0
        do i = 1, arguments%n
            associate (word => arguments%items(i)%s)
                e = INVALID
                if (len(word) == 0 .or. scan(word, ' ' // achar(9)) > 0) return
                e = TOO_LONG
                if (n + len(word) > WORDS_LENGTH) return
                do k = 1, len(word)
                    words(n + k) = word(k:k)
                end do
                n = n + len(word) + 1
            end associate
        end do
        e = 0
    end subroutine put_words

    subroutine open_streams(job, run, theirs, e)
        !! Both ends of each new queue. `theirs`: what the program gets as input,
        !! output and messages, 0 for what is no queue.
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        integer(int64), intent(out) :: theirs(3)
        integer(c_int), intent(out) :: e
        integer(int64) :: ours
        e = 0
        theirs = 0
        if (allocated(job%new_terminal)) then
            call open_pair(ours, theirs(1), e)
            if (e /= 0) return
            theirs(2:3) = theirs(1)
            run%terminal = 0
            run%input%handle = system_call(60, ours, MAY_WRITE)
            run%output%handle = system_call(60, ours, MAY_READ)
            call close_all([ours])
            if (min(run%input%handle, run%output%handle) < 0) e = NO_ROOM
            return
        end if
        ! The kernel stops a program that asks for a console that it has not got,
        ! but a queue that nobody writes to is at its end
        if (job%input%kind /= STREAM_SAME) call open_pair(run%input%handle, theirs(1), e)
        if (job%input%kind == STREAM_NOTHING .and. e == 0) then
            call close_all([run%input%handle])
            run%input%handle = NO_HANDLE
        end if
        if (e == 0 .and. job%output%kind == STREAM_PIPE) call open_pair(run%output%handle, theirs(2), e)
        if (e == 0 .and. job%error%kind == STREAM_PIPE) call open_pair(run%error%handle, theirs(3), e)
        if (job%error%kind == STREAM_OUTPUT) theirs(3) = theirs(2)
    end subroutine open_streams

    subroutine open_pair(ours, theirs, e)
        integer(int64), intent(out) :: ours, theirs
        integer(c_int), intent(out) :: e
        integer(int64), target :: pair(2)
        pair = 0
        e = 0
        if (system_call(50, PROCESSES, transfer(c_loc(pair), 0_int64)) /= 0) e = NO_ROOM
        ours = pair(1)
        theirs = pair(2)
        if (e /= 0) ours = NO_HANDLE
    end subroutine open_pair

    subroutine close_all(handles)
        integer(int64), intent(in) :: handles(:)
        integer(int64) :: ignored
        integer :: k
        do k = 1, size(handles)
            if (handles(k) < 16 .or. any(handles(:k - 1) == handles(k))) cycle
            ignored = system_call(53, handles(k))
        end do
    end subroutine close_all

    integer(c_int) function jobs_collect(run, ended) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(out) :: ended
        integer(int64) :: status
        e = 0
        status = system_call(43, PROCESSES, run%handle, 1_int64)
        ended = status /= STILL_RUNS
        if (.not. ended) return
        run%result%exit_code = int(max(status, 0_int64))
        run%result%stopped = run%stopping
    end function jobs_collect

    integer(c_int) function jobs_stop(run, politely) result(e)
        !! There is no request that a program could refuse.
        type(program_t), intent(inout) :: run
        logical, intent(in) :: politely
        associate (unused => politely); end associate
        e = 0
        if (system_call(43, PROCESSES, run%handle, 1_int64) /= STILL_RUNS) return
        if (system_call(44, PROCESSES, run%handle) /= 0) e = NOT_FOUND
    end function jobs_stop

    integer(c_int) function jobs_measure(run) result(e)
        type(program_t), intent(inout) :: run
        associate (unused => run); end associate
        e = MISSING
    end function jobs_measure

    integer(c_int) function jobs_replace(job) result(e)
        type(job_t), intent(in) :: job
        associate (unused => job); end associate
        e = MISSING
    end function jobs_replace

    integer(c_int) function jobs_hold(file) result(e)
        integer(int64), intent(in) :: file
        associate (unused => file); end associate
        e = MISSING
    end function jobs_hold

    integer(c_int) function jobs_let_go(file) result(e)
        integer(int64), intent(in) :: file
        associate (unused => file); end associate
        e = 0
    end function jobs_let_go

    integer(c_int) function jobs_resize(run, size) result(e)
        !! A queue has no size yet that a program could ask for.
        type(program_t), intent(in) :: run
        type(terminal_size_t), intent(in) :: size
        associate (unused => run, unused_too => size); end associate
        e = 0
    end function jobs_resize

    subroutine jobs_release(run)
        type(program_t), intent(inout) :: run
        run%terminal = NO_HANDLE
        run%alert = NO_HANDLE
    end subroutine jobs_release

    integer(c_int) function own_input(buffer, limit, got) result(e)
        !! The kernel gives one byte at a time and says -1 for "none yet" as well
        !! as for the end, except to who waits.
        character(kind=c_char), intent(inout) :: buffer(:)
        integer(int64), intent(in) :: limit
        integer(int64), intent(out) :: got
        integer(int64) :: byte, waited
        e = 0
        got = 0
        waited = 0
        do while (got == 0)
            if (limit < 0) then
                byte = system_call(1, CONSOLE)
                if (byte < 0) return
            else
                byte = system_call(17, CONSOLE)
                if (byte < 0 .and. waited >= limit) then
                    got = -1
                    return
                end if
                if (byte < 0) call sleep_fortos(TICK)
                waited = waited + 2 * TICK
            end if
            if (byte < 0) cycle
            got = 1
            buffer(1) = achar(int(byte), c_char)
        end do
        do while (got < size(buffer))
            byte = system_call(17, CONSOLE)
            if (byte < 0) return
            got = got + 1
            buffer(got) = achar(int(byte), c_char)
        end do
    end function own_input

    ! ------ Queues

    integer(c_int) function queue_make(queue) result(e)
        type(queue_t), intent(inout) :: queue
        integer :: k
        k = findloc(is_used, .false., dim=1)
        e = NO_ROOM
        if (k == 0) return
        is_used(k) = .true.
        is_woken(k) = .false.
        queue%handle = k
        e = 0
    end function queue_make

    integer(c_int) function queue_add(queue, index) result(e)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        associate (source => queue%sources(index))
            e = 0
            select case (source%kind)
            case (SOURCE_READ, SOURCE_ACCEPT)
                call wait_add(queue%handle, ITEM_READ, source%handle)
            case (SOURCE_PROGRAM)
                call wait_add(queue%handle, ITEM_PROGRAM, source%handle)
            case (SOURCE_WRITE)
                source%done = 0
            case default
                e = MISSING
            end select
        end associate
    end function queue_add

    subroutine queue_drop(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        integer :: k
        associate (source => queue%sources(index))
            if (source%kind == SOURCE_PROGRAM) then
                call wait_drop(queue%handle, ITEM_PROGRAM, source%handle)
            else if (source%kind /= SOURCE_WRITE) then
                call wait_drop(queue%handle, ITEM_READ, source%handle)
            end if
        end associate
        do k = index, queue%n - 1
            queue%sources(k) = queue%sources(k + 1)
        end do
        queue%n = queue%n - 1
    end subroutine queue_drop

    subroutine queue_destroy(queue)
        type(queue_t), intent(inout) :: queue
        call wait_drop_all(queue%handle)
        is_used(queue%handle) = .false.
    end subroutine queue_destroy

    integer(c_int) function queue_signal(queue) result(e)
        type(queue_t), intent(in) :: queue
        e = 0
        if (queue%handle /= NO_HANDLE) is_woken(queue%handle) = .true.
    end function queue_signal

    integer(c_int) function queue_take(queue, limit, event) result(e)
        type(queue_t), intent(inout) :: queue
        integer(int64), intent(in) :: limit
        type(event_t), intent(inout) :: event
        integer(int64), allocatable :: items(:, :)
        integer, allocatable :: owners(:)
        integer(int64) :: time
        integer :: k, n, at
        logical :: is_writing
        e = 0
        if (is_woken(queue%handle)) then
            is_woken(queue%handle) = .false.
            event%kind = EVENT_WOKEN
            return
        end if
        allocate (items(2, queue%n), owners(queue%n))
        n = 0
        is_writing = .false.
        ! Behind the source that came last, so that none is forgotten
        do k = 1, queue%n
            at = modulo(queue%last + k - 1, queue%n) + 1
            if (queue%sources(at)%kind == SOURCE_WRITE) then
                call go_on_writing(queue, at, event)
                if (event%kind /= EVENT_NONE) return
                is_writing = .true.
                cycle
            end if
            n = n + 1
            owners(n) = at
            items(1, n) = merge(ITEM_PROGRAM, ITEM_READ, queue%sources(at)%kind == SOURCE_PROGRAM)
            items(2, n) = queue%sources(at)%handle
        end do
        ! The kernel does not say when a full queue has room again
        time = limit
        if (is_writing .and. (limit < 0 .or. limit > TICK)) time = TICK
        k = wait_among(items(:, 1:n), time)
        if (k == 0) return
        queue%last = owners(k)
        call take_from(queue, owners(k), event)
    end function queue_take

    subroutine go_on_writing(queue, at, event)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: at
        type(event_t), intent(inout) :: event
        character(len=:), allocatable, target :: text
        integer(int64) :: n, sent
        associate (source => queue%sources(at))
            text = source%text
            do while (source%done < len(text))
                n = min(PART, len(text) - source%done)
                sent = system_call(51, source%handle, transfer(c_loc(text), 0_int64) + source%done, n, 0_int64, AT_ONCE)
                ! A part may fit where the whole one does not
                do while (sent == FULL .and. n > 1)
                    n = n / 2
                    sent = system_call(51, source%handle, transfer(c_loc(text), 0_int64) + source%done, n, 0_int64, AT_ONCE)
                end do
                if (sent == FULL) return
                if (sent < 0) exit
                source%done = source%done + sent
            end do
            event%kind = merge(EVENT_WRITTEN, EVENT_CLOSED, source%done >= len(text))
            event%tag = source%tag
        end associate
        call queue_drop(queue, at)
    end subroutine go_on_writing

    subroutine take_from(queue, at, event)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: at
        type(event_t), intent(inout) :: event
        character(len=PART), target :: buffer
        integer(int64), target :: passed
        integer(int64) :: n
        associate (source => queue%sources(at))
            event%tag = source%tag
            if (source%kind == SOURCE_PROGRAM) then
                event%kind = EVENT_ENDED
            else
                passed = 0
                n = system_call(52, source%handle, transfer(c_loc(buffer), 0_int64), PART, &
                    transfer(c_loc(passed), 0_int64), AT_ONCE)
                if (n == NOTHING_THERE) return
                if (source%kind == SOURCE_ACCEPT) then
                    event%kind = EVENT_CONNECTED
                    event%connection%handle = passed
                    if (passed > 0) return
                else if (n > 0 .or. passed > 0) then
                    event%kind = EVENT_DATA
                    event%text = buffer(1:n)
                    call collect_memory(source%handle, passed, event)
                    return
                end if
                event%kind = EVENT_CLOSED
            end if
        end associate
        call queue_drop(queue, at)
    end subroutine take_from

    subroutine collect_memory(handle, first, event)
        !! A call gives one common memory, but the bytes of several messages.
        integer(int64), intent(in) :: handle, first
        type(event_t), intent(inout) :: event
        integer(int64), target :: passed
        character(len=1), target :: nothing
        integer(int64) :: ignored
        if (first <= 0) return
        event%memory = [first]
        do
            passed = 0
            ignored = system_call(52, handle, transfer(c_loc(nothing), 0_int64), 0_int64, &
                transfer(c_loc(passed), 0_int64), AT_ONCE)
            if (passed <= 0) return
            event%memory = [event%memory, passed]
        end do
    end subroutine collect_memory
#endif
end module fortstd_program_fortos
