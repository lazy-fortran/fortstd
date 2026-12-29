module fortstd_program
    !! Starting programs and waiting. A program gets a record of what it may
    !! use. A queue collects what happens: bytes that were read or written, the
    !! end of a program, a call from another thread. Names of programs, folders
    !! and arguments keep blanks at their end.
    use iso_c_binding, only: c_int, c_char, c_null_char
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t, to_upper
    use fortstd_system
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_program_types
    use fortstd_network_types, only: connection_t, listener_t
    use fortstd_terminal_types, only: terminal_t, terminal_size_t
    use fortstd_host
    ! As in fortstd_host, only one of them has contents.
    use fortstd_program_posix
    use fortstd_program_windows
    use fortstd_program_fortos
    use fortstd_program_none
    implicit none
    private

    public :: STREAM_NOTHING, STREAM_SAME, STREAM_FILE, STREAM_PIPE, STREAM_OUTPUT
    public :: EVENT_NONE, EVENT_DATA, EVENT_CLOSED, EVENT_WRITTEN, EVENT_ENDED, EVENT_WOKEN, &
        EVENT_CHANGED, EVENT_REMOVED, EVENT_RESCAN, EVENT_CONNECTED, EVENT_RESIZED
    public :: stream_t, job_t, pipe_t, program_t, program_result_t, program_usage_t, event_t, queue_t, terminal_size_t

    public :: program_start, program_result, program_stop, program_close, program_run, program_usage, &
        program_hold, program_let_go, program_replace, program_resize, pipe_close
    public :: queue_open, queue_close, queue_read, queue_write, queue_accept, queue_program, queue_folder, &
        queue_remove, queue_wait, queue_wake
    public :: environment_copy, environment_set, program_arguments, input_read

    integer(int64), parameter :: LONGEST = 2_int64**62     ! 146 years, so that no deadline overflows

    interface queue_read
        module procedure read_pipe, read_connection, read_terminal
    end interface queue_read

    interface queue_write
        module procedure write_pipe, write_connection
    end interface queue_write

    type :: text_t
        character(len=:), allocatable :: buffer
        integer(int64) :: n = 0
    contains
        procedure :: add => text_add
        procedure :: all => text_all
    end type text_t

contains

    ! programs

    logical function possible(action, status)
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        possible = system_can(CAN_START_PROGRAMS)
        if (.not. possible) status = status_fail(STD_ERR_UNSUPPORTED, action // &
            ': this system cannot start programs')
    end function possible

    subroutine program_start(run, job, status)
        !! Returns once the program runs. It is found as by `program_find`. With
        !! STREAM_PIPE the caller's end is in `run%input`, `run%output` or
        !! `run%error`. The program and its descendants end with `program_close`
        !! and with the caller, however that ends, unless the job lets them
        !! outlive it.
        !!
        !! With `job%root` the program sees this folder as `/`. `program` and
        !! `root_folder` are names in it. The program is user 0 there, finds
        !! /dev/null, zero, full, random and urandom, no other file, no other
        !! process and no network, and all it started ends with it. The kernel
        !! of the system is shared, so this is no protection against a program
        !! that attacks it. STD_ERR_UNSUPPORTED without CAN_CONFINE.
        !!
        !! With `job%new_terminal` all three streams of the program lead to a
        !! new terminal. The caller is the screen and the keyboard: it reads
        !! `run%output` and writes keys to `run%input`. The end of the output
        !! arrives as EVENT_CLOSED, but Windows before 11 24H2 reports only
        !! the end of the program.
        type(program_t), intent(out) :: run
        type(job_t), intent(in) :: job
        type(status_t), intent(out) :: status
        type(job_t) :: found
        call prepare(job, 'start', found, status)
        if (.not. status%ok()) return
        call report(status, jobs_start(found, run), 'start', job%program)
    end subroutine program_start

    subroutine program_resize(run, size, status)
        !! Gives the new terminal of the program another size and tells the
        !! program.
        type(program_t), intent(in) :: run
        type(terminal_size_t), intent(in) :: size
        type(status_t), intent(out) :: status
        if (run%terminal == NO_HANDLE) then
            status = status_fail(STD_ERR_ARGUMENT, 'resize: the program has no terminal of its own')
            return
        end if
        call report(status, jobs_resize(run, size), 'resize')
    end subroutine program_resize

    subroutine program_replace(job, status)
        !! The caller becomes the program and keeps its number, working folder
        !! and streams, whatever the job says about them. It returns only if
        !! that fails. Programs that the caller started end, unless their jobs
        !! let them outlive it. Windows cannot do this.
        type(job_t), intent(in) :: job
        type(status_t), intent(out) :: status
        type(job_t) :: found
        call prepare(job, 'replace by', found, status)
        if (status%ok()) call report(status, jobs_replace(found), 'replace by', job%program)
    end subroutine program_replace

    subroutine prepare(job, action, found, status)
        !! `found` has the path of the program.
        type(job_t), intent(in) :: job
        character(*), intent(in) :: action
        type(job_t), intent(out) :: found
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: here
        integer :: k
        if (.not. possible(action, status)) return
        if (.not. allocated(job%program)) then
            status = status_fail(STD_ERR_ARGUMENT, action // ': no program given')
            return
        end if
        if (.not. usable(job%program, action, status)) return
        if (allocated(job%name)) then
            if (index(job%name, c_null_char) > 0) then
                status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // ': NUL in its name')
                return
            end if
        end if
        do k = 1, job%arguments%n
            if (index(job%arguments%items(k)%s, c_null_char) > 0) &
                status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // ': NUL in an argument')
        end do
        if (allocated(job%environment)) then
            do k = 1, job%environment%n
                if (index(job%environment%items(k)%s, c_null_char) > 0) &
                    status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // ': NUL in the environment')
            end do
        end if
        if (.not. status%ok()) return
        if (allocated(job%new_terminal)) then
            if (.not. system_can(CAN_USE_TERMINAL)) &
                status = status_fail(STD_ERR_UNSUPPORTED, action // ': this system has no terminals')
            if (job%terminal .or. allocated(job%root)) &
                status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // &
                ': a new terminal excludes a root and the terminal of the caller')
            if (.not. status%ok()) return
        end if
        found = job
        if (allocated(job%root)) then
            if (.not. system_can(CAN_CONFINE)) then
                status = status_fail(STD_ERR_UNSUPPORTED, action // ' ' // job%program // &
                    ': this system cannot give a program a root of its own')
                return
            end if
            if (.not. usable(job%root, action, status)) return
            if (allocated(job%root_folder)) then
                if (index(job%root_folder, c_null_char) > 0) &
                    status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // ': NUL in the folder')
            end if
            if (job%terminal .or. job%leave_descendants .or. job%folder%handle /= NO_HANDLE) &
                status = status_fail(STD_ERR_ARGUMENT, action // ' ' // job%program // &
                ': with a root there is no terminal, no other folder and nothing that stays')
            return
        end if
        call program_find(job%program, found%program, status)
        if (.not. status%ok()) return
        if (job%folder%handle /= NO_HANDLE .and. .not. is_absolute(found%program)) then
            ! the system would look from the new working folder
            call name_resolve('.', here, status)
            if (.not. status%ok()) return
            found%program = here // '/' // found%program
        end if
    end subroutine prepare

    pure logical function is_absolute(name)
        character(*), intent(in) :: name
        is_absolute = name(1:1) == '/'
#ifdef FORTSTD_WINDOWS
        is_absolute = is_absolute .or. name(1:1) == '\'
        if (len(name) > 1) is_absolute = is_absolute .or. name(2:2) == ':'
#endif
    end function is_absolute

    subroutine program_result(run, result, status, wait)
        !! The result once the program has ended. Until then the status is
        !! STD_ERR_BUSY without `wait`. Descendants that are still running are
        !! stopped now, unless the job lets them outlive the program.
        type(program_t), intent(inout) :: run
        type(program_result_t), intent(out) :: result
        type(status_t), intent(out) :: status
        logical, intent(in), optional :: wait
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: closing
        logical :: ended, waits
        waits = .false.
        if (present(wait)) waits = wait
        if (.not. run%ended) then
            if (run%handle == NO_HANDLE) then
                status = status_fail(STD_ERR_ARGUMENT, 'result: no program was started')
                return
            end if
            call report(status, jobs_collect(run, ended), 'result')
            if (.not. status%ok()) return
            if (.not. ended .and. waits) then
                call queue_open(queue, status)
                if (status%ok()) call queue_program(queue, run, 1, status)
                if (status%ok()) call queue_wait(queue, event, status)
                call queue_close(queue, closing)
                if (.not. status%ok()) return
                call report(status, jobs_collect(run, ended), 'result')
                if (.not. status%ok()) return
            end if
            run%ended = ended
            if (.not. ended) then
                status = status_fail(STD_ERR_BUSY, 'result: the program is running')
                return
            end if
        end if
        result = run%result
    end subroutine program_result

    subroutine program_stop(run, status, politely)
        !! Stops the program with its descendants at once, or `politely` with a
        !! request that it may refuse. In a new terminal the request says that
        !! the terminal closes, which shells obey. Windows knows no such request and stops
        !! at once. The end arrives as usual, see `queue_program`.
        type(program_t), intent(inout) :: run
        type(status_t), intent(out) :: status
        logical, intent(in), optional :: politely
        logical :: asks
        if (run%ended .or. run%handle == NO_HANDLE) return
        asks = .false.
        if (present(politely)) asks = politely
        run%stopping = .true.
        call report(status, jobs_stop(run, asks), 'stop')
    end subroutine program_stop

    subroutine program_usage(run, usage, status)
        !! To be asked while the program runs. Peaks between two questions are
        !! kept by the system for each process, but a process that ended
        !! between them is not seen. After the result it is the last answer.
        type(program_t), intent(inout) :: run
        type(program_usage_t), intent(out) :: usage
        type(status_t), intent(out) :: status
        if (.not. run%ended) then
            if (run%handle == NO_HANDLE) then
                status = status_fail(STD_ERR_ARGUMENT, 'usage: no program was started')
                return
            end if
            call report(status, jobs_measure(run), 'usage')
        end if
        usage = run%usage
    end subroutine program_usage

    subroutine program_hold(file, status)
        !! Keeps the file open, and so its lock, until the programs of this
        !! caller have ended, if the caller ends before them. Whoever gets the
        !! lock then finds none of them. The lock lasts until `file_unlock` or
        !! `program_let_go`, not only until the file is closed.
        type(file_t), intent(in) :: file
        type(status_t), intent(out) :: status
        if (.not. possible('hold', status)) return
        call report(status, jobs_hold(file%handle), 'hold')
    end subroutine program_hold

    subroutine program_let_go(file, status)
        !! To be called before the file is closed.
        type(file_t), intent(in) :: file
        type(status_t), intent(out) :: status
        call report(status, jobs_let_go(file%handle), 'let go')
    end subroutine program_let_go

    subroutine program_close(run, status)
        !! Closes the pipes and stops the program, if it is still running.
        type(program_t), intent(inout) :: run
        type(status_t), intent(out) :: status
        type(program_result_t) :: result
        type(status_t) :: other
        call pipe_close(run%input, other)
        call pipe_close(run%output, other)
        call pipe_close(run%error, other)
        if (run%handle /= NO_HANDLE .and. .not. run%ended) then
            call program_stop(run, status)
            if (status%ok()) call program_result(run, result, status, wait=.true.)
        end if
        call jobs_release(run)
        run%handle = NO_HANDLE
        run%group = NO_HANDLE
    end subroutine program_close

    subroutine pipe_close(pipe, status)
        !! The program sees the end of its input.
        type(pipe_t), intent(inout) :: pipe
        type(status_t), intent(out) :: status
        if (pipe%handle == NO_HANDLE) return
        call report(status, host_close(pipe%handle), 'close pipe')
        pipe%handle = NO_HANDLE
    end subroutine pipe_close

    subroutine program_run(job, result, status, input, output, error, limit)
        !! Starts a program and waits for its end. `input` is given to it,
        !! `output` and `error` are what it wrote. After `limit` nanoseconds it
        !! is stopped. An exit code other than 0 is no error of the status.
        type(job_t), intent(in) :: job
        type(program_result_t), intent(out) :: result
        type(status_t), intent(out) :: status
        character(*), intent(in), optional :: input
        character(len=:), allocatable, intent(out), optional :: output, error
        integer(int64), intent(in), optional :: limit
        integer, parameter :: ENDING = 1, INPUT_DONE = 2, FROM_OUTPUT = 3, FROM_ERROR = 4
        type(job_t) :: started
        type(program_t) :: run
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: other
        type(text_t) :: texts(FROM_OUTPUT:FROM_ERROR)
        integer(int64) :: deadline
        integer :: open_sources
        logical :: timed_out

        started = job
        if (present(input)) started%input = stream_t(STREAM_PIPE)
        if (present(output)) started%output = stream_t(STREAM_PIPE)
        if (present(error)) started%error = stream_t(STREAM_PIPE)
        deadline = -1
        if (present(limit)) deadline = time_steady() + min(max(0_int64, limit), LONGEST)
        timed_out = .false.
        open_sources = 1
        call queue_open(queue, status)
        if (status%ok()) call program_start(run, started, status)
        if (status%ok()) call queue_program(queue, run, ENDING, status)
        if (status%ok() .and. present(input)) then
            open_sources = open_sources + 1
            call queue_write(queue, run%input, input, INPUT_DONE, status)
        end if
        if (status%ok() .and. present(output)) then
            open_sources = open_sources + 1
            call queue_read(queue, run%output, FROM_OUTPUT, status)
        end if
        if (status%ok() .and. present(error)) then
            open_sources = open_sources + 1
            call queue_read(queue, run%error, FROM_ERROR, status)
        end if
        do while (status%ok() .and. open_sources > 0)
            if (deadline >= 0) then
                call queue_wait(queue, event, status, max(0_int64, deadline - time_steady()))
            else
                call queue_wait(queue, event, status)
            end if
            if (.not. status%ok()) exit
            select case (event%kind)
            case (EVENT_NONE)
                timed_out = .true.
                deadline = -1
                call program_stop(run, status)
            case (EVENT_DATA)
                call texts(event%tag)%add(event%text)
            case (EVENT_ENDED)
                open_sources = open_sources - 1
                ! stops descendants, which would keep the pipes open
                call program_result(run, result, status)
            case (EVENT_CLOSED, EVENT_WRITTEN)
                open_sources = open_sources - 1
                if (event%tag == INPUT_DONE) call pipe_close(run%input, other)
            end select
        end do
        call queue_close(queue, other)
        call program_close(run, other)
        result%timed_out = timed_out
        if (present(output)) call texts(FROM_OUTPUT)%all(output)
        if (present(error)) call texts(FROM_ERROR)%all(error)
    end subroutine program_run

    subroutine text_add(self, part)
        class(text_t), intent(inout) :: self
        character(*), intent(in) :: part
        character(len=:), allocatable :: grown
        integer(int64) :: room
        if (.not. allocated(self%buffer)) allocate (character(len=65536) :: self%buffer)
        if (self%n + len(part) > len(self%buffer, int64)) then
            room = max(2 * len(self%buffer, int64), self%n + len(part))
            allocate (character(len=room) :: grown)
            grown(1:self%n) = self%buffer(1:self%n)
            call move_alloc(grown, self%buffer)
        end if
        self%buffer(self%n + 1:self%n + len(part)) = part
        self%n = self%n + len(part)
    end subroutine text_add

    subroutine text_all(self, text)
        !! No function, since gfortran keeps the length of its result in one
        !! place for all threads (GCC bug 113797).
        class(text_t), intent(in) :: self
        character(len=:), allocatable, intent(out) :: text
        text = ''
        if (self%n > 0) text = self%buffer(1:self%n)
    end subroutine text_all

    ! waiting

    subroutine queue_open(queue, status)
        type(queue_t), intent(out) :: queue
        type(status_t), intent(out) :: status
        if (.not. possible('open queue', status)) return
        allocate (queue%sources(4), queue%retired(0))
        call report(status, queue_make(queue), 'open queue')
    end subroutine queue_open

    subroutine queue_close(queue, status)
        !! Pipes and programs stay open.
        type(queue_t), intent(inout) :: queue
        type(status_t), intent(out) :: status
        if (queue%handle == NO_HANDLE) return
        call queue_destroy(queue)
        queue%handle = NO_HANDLE
        queue%waker = NO_HANDLE
        queue%n = 0
        queue%first = 1
        queue%n_ready = 0
    end subroutine queue_close

    subroutine add_source(queue, source, action, status)
        type(queue_t), intent(inout) :: queue
        type(source_t), intent(in) :: source
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        type(source_t), allocatable :: grown(:)
        integer(c_int) :: e
        if (queue%handle == NO_HANDLE) then
            status = status_fail(STD_ERR_ARGUMENT, action // ': the queue is not open')
            return
        end if
        if (queue%n == size(queue%sources)) then
            allocate (grown(2 * queue%n))
            grown(1:queue%n) = queue%sources
            call move_alloc(grown, queue%sources)
        end if
        queue%n = queue%n + 1
        queue%sources(queue%n) = source
        queue%last_id = queue%last_id + 1
        queue%sources(queue%n)%id = queue%last_id
        e = queue_add(queue, queue%n)
        if (e /= 0) queue%n = queue%n - 1
        call report(status, e, action)
    end subroutine add_source

    subroutine read_pipe(queue, pipe, tag, status)
        !! Everything that arrives comes as EVENT_DATA, the end as EVENT_CLOSED.
        !! At most one block of 64 KiB is read ahead, so a program that writes
        !! faster than its events are taken waits at its full pipe.
        type(queue_t), intent(inout) :: queue
        type(pipe_t), intent(in) :: pipe
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_READ
        source%tag = tag
        source%handle = pipe%handle
        call add_source(queue, source, 'read', status)
    end subroutine read_pipe

    subroutine read_connection(queue, connection, tag, status)
        !! As for a pipe. The other side then waits before it sends more.
        type(queue_t), intent(inout) :: queue
        type(connection_t), intent(in) :: connection
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_READ
        source%tag = tag
        source%handle = connection%handle
        source%network = .true.
        call add_source(queue, source, 'receive', status)
    end subroutine read_connection

    subroutine read_terminal(queue, terminal, tag, status)
        !! What is typed comes as EVENT_DATA. After EVENT_RESIZED the new size
        !! can be asked for.
        type(queue_t), intent(inout) :: queue
        type(terminal_t), intent(in) :: terminal
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        if (terminal%input == NO_HANDLE) then
            status = status_fail(STD_ERR_ARGUMENT, 'read from terminal: not open')
            return
        end if
        source%kind = SOURCE_TERMINAL
        source%tag = tag
        source%handle = terminal%input
        call add_source(queue, source, 'read from terminal', status)
        if (.not. status%ok() .or. terminal%notice == NO_HANDLE) return
        source%kind = SOURCE_RESIZE
        source%handle = terminal%notice
        call add_source(queue, source, 'read from terminal', status)
    end subroutine read_terminal

    subroutine write_pipe(queue, pipe, text, tag, status)
        !! EVENT_WRITTEN reports that all of `text` was taken, EVENT_CLOSED that
        !! the program stopped reading. Only then a pipe takes the next text.
        type(queue_t), intent(inout) :: queue
        type(pipe_t), intent(in) :: pipe
        character(*), intent(in) :: text
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_WRITE
        source%tag = tag
        source%handle = pipe%handle
        source%text = text
        call add_source(queue, source, 'write', status)
    end subroutine write_pipe

    subroutine write_connection(queue, connection, text, tag, status)
        !! EVENT_WRITTEN reports that the system has taken all of `text`,
        !! EVENT_CLOSED that the connection is broken.
        type(queue_t), intent(inout) :: queue
        type(connection_t), intent(in) :: connection
        character(*), intent(in) :: text
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_WRITE
        source%tag = tag
        source%handle = connection%handle
        source%text = text
        source%network = .true.
        call add_source(queue, source, 'send', status)
    end subroutine write_connection

    subroutine queue_accept(queue, listener, tag, status)
        !! Every new connection comes as EVENT_CONNECTED in `event%connection`,
        !! which the caller closes. If the system could not give one, for example
        !! because the program has too many files open, `event%status` says why.
        type(queue_t), intent(inout) :: queue
        type(listener_t), intent(in) :: listener
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_ACCEPT
        source%tag = tag
        source%handle = listener%handle
        source%network = .true.
        call add_source(queue, source, 'accept', status)
    end subroutine queue_accept

    subroutine queue_program(queue, run, tag, status)
        !! The end of the program comes as EVENT_ENDED. Then `program_result`
        !! has the result.
        type(queue_t), intent(inout) :: queue
        type(program_t), intent(in) :: run
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(source_t) :: source
        source%kind = SOURCE_PROGRAM
        source%tag = tag
        source%handle = run%alert
        call add_source(queue, source, 'wait for program', status)
    end subroutine queue_program

    subroutine queue_folder(queue, folder, tag, status, without, below, attributes)
        !! Changes in the folder and everything below it, with `below=.false.`
        !! only in the folder itself. EVENT_CHANGED names what is new or has
        !! other contents, EVENT_REMOVED what is gone, both relative to the
        !! folder, and `event%entry` its kind. With `attributes` EVENT_CHANGED
        !! also comes for other permissions, owners and times, without a name
        !! for those of the folder itself. A folder that was moved in or away
        !! may be named alone, for all it contains. After EVENT_RESCAN changes were
        !! lost: list the named folder again, or all if there is no name.
        !! EVENT_CLOSED comes if the watched folder itself is gone. `without`
        !! has names in the folder that are left out with their contents, such
        !! as a folder for build results. "**/x" leaves out x at any depth.
        !! Links are not followed. A change may come more than once. The folder may be closed after the call.
        type(queue_t), intent(inout) :: queue
        type(folder_t), intent(in) :: folder
        integer, intent(in) :: tag
        type(status_t), intent(out) :: status
        type(string_list_t), intent(in), optional :: without
        logical, intent(in), optional :: below, attributes
        type(source_t) :: source
        if (folder%handle == NO_HANDLE) then
            status = status_fail(STD_ERR_ARGUMENT, 'watch: the folder is not open')
            return
        end if
        source%kind = SOURCE_FOLDER
        source%tag = tag
        source%folder = folder%handle
        if (allocated(folder%path)) source%root = folder%path
        if (present(without)) source%without = without
        if (present(below)) source%below = below
        if (present(attributes)) source%attributes = attributes
        call add_source(queue, source, 'watch', status)
    end subroutine queue_folder

    subroutine queue_remove(queue, tag)
        !! Forgets the sources with this tag. Do this before their pipe or
        !! program is closed, if the queue stays in use. No event with this tag
        !! comes afterwards.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: tag
        integer :: k
        do k = queue%n, 1, -1
            if (queue%sources(k)%tag == tag) call queue_drop(queue, k)
        end do
        do k = queue%first, queue%n_ready
            if (queue%ready(k)%tag == tag) queue%ready(k)%kind = EVENT_NONE
        end do
    end subroutine queue_remove

    subroutine input_read(text, ended, status, limit)
        !! What arrives on this program's standard input, as soon as something
        !! does. `text` is empty at the end and after `limit` nanoseconds, which a
        !! console of Windows ignores. A `read` statement for the same input would
        !! miss bytes.
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: ended
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        character(kind=c_char) :: buffer(65536)
        integer(int64) :: deadline, rest, got
        integer(c_int) :: e
        integer :: k
        rest = -1
        if (present(limit)) then
            rest = min(max(0_int64, limit), LONGEST)
            deadline = time_steady() + rest
        end if
        do
            e = own_input(buffer, rest, got)
            if (e /= 0 .or. got >= 0 .or. rest == 0) exit
            if (present(limit)) rest = max(0_int64, deadline - time_steady())
        end do
        ended = got == 0
        allocate (character(len=max(0_int64, got)) :: text)
        do k = 1, len(text)
            text(k:k) = buffer(k)
        end do
        call report(status, e, 'read standard input')
    end subroutine input_read

    subroutine queue_wait(queue, event, status, limit)
        !! The next event. EVENT_NONE comes after `limit` nanoseconds. Without a
        !! limit it waits, also if the queue has no source.
        type(queue_t), intent(inout) :: queue
        type(event_t), intent(out) :: event
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        integer(int64) :: deadline, rest
        integer(c_int) :: e
        if (queue%handle == NO_HANDLE) then
            status = status_fail(STD_ERR_ARGUMENT, 'wait: the queue is not open')
            return
        end if
        rest = -1
        if (present(limit)) then
            rest = min(max(0_int64, limit), LONGEST)
            deadline = time_steady() + rest
        end if
        e = 0
        do
            call take_ready(queue, event)
            if (event%kind /= EVENT_NONE) exit
            e = queue_take(queue, rest, event)
            if (e /= 0 .or. event%kind /= EVENT_NONE) exit
            if (queue%n_ready > 0) cycle
            if (present(limit)) then
                rest = deadline - time_steady()
                if (rest <= 0) exit
            end if
        end do
        call report(status, e, 'wait')
        if (event%status%system_error /= 0) &
            call report(event%status, int(event%status%system_error, c_int), 'stream')
    end subroutine queue_wait

    subroutine take_ready(queue, event)
        type(queue_t), intent(inout) :: queue
        type(event_t), intent(inout) :: event
        do while (queue%first <= queue%n_ready)
            associate (next => queue%ready(queue%first))
                queue%first = queue%first + 1
                if (next%kind == EVENT_NONE) cycle
                event%kind = next%kind
                event%tag = next%tag
                call move_alloc(next%text, event%text)
                event%entry = next%entry
                event%status%system_error = next%status%system_error
                return
            end associate
        end do
        queue%first = 1
        queue%n_ready = 0
    end subroutine take_ready

    subroutine queue_wake(queue, status)
        !! Lets `queue_wait` return EVENT_WOKEN. Any thread may call it. Several
        !! calls may give one event.
        type(queue_t), intent(in) :: queue
        type(status_t), intent(out) :: status
        call report(status, queue_signal(queue), 'wake')
    end subroutine queue_wake

    ! environment

    subroutine program_arguments(list)
        !! The arguments of this program. Unlike get_command_argument, it gives
        !! UTF-8 on Windows too.
        type(string_list_t), intent(out) :: list
#ifdef FORTSTD_WINDOWS
        call jobs_arguments(list)
#else
        character(len=:), allocatable :: text
        integer :: k, n
        do k = 1, command_argument_count()
            call get_command_argument(k, length=n)
            allocate (character(len=n) :: text)
            if (n > 0) call get_command_argument(k, text)
            call list%push(text)
            deallocate (text)
        end do
#endif
    end subroutine program_arguments

    subroutine environment_copy(list)
        !! The environment of this program as NAME=value.
        type(string_list_t), intent(out) :: list
        call jobs_environment(list)
    end subroutine environment_copy

    subroutine environment_set(list, name, value)
        !! Adds or replaces a variable, and removes it without a value.
        type(string_list_t), intent(inout) :: list
        character(*), intent(in) :: name
        character(*), intent(in), optional :: value
        type(string_list_t) :: kept
        integer :: k
        do k = 1, list%n
            if (.not. names_it(list%items(k)%s)) call kept%push(list%items(k)%s)
        end do
        if (present(value)) call kept%push(name // '=' // value)
        list = kept
    contains
        logical function names_it(entry)
            character(*), intent(in) :: entry
            names_it = .false.
            if (len(entry) <= len(name)) return
            if (entry(len(name) + 1:len(name) + 1) /= '=') return
#ifdef FORTSTD_WINDOWS
            names_it = to_upper(entry(1:len(name))) == to_upper(name)
#else
            names_it = entry(1:len(name)) == name
#endif
        end function names_it
    end subroutine environment_set

end module fortstd_program
