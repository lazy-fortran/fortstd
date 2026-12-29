module fortstd_program_types
    !! Types and constants shared by the interface for programs and waiting and
    !! its version for each operating system.
    use iso_fortran_env, only: int64
    use iso_c_binding, only: c_ptr, c_null_ptr
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system_types, only: file_t, folder_t, NO_HANDLE
    use fortstd_network_types, only: connection_t
    use fortstd_terminal_types, only: terminal_size_t
    implicit none
    private

    ! where standard input, output or error of a started program leads
    integer, parameter, public :: STREAM_NOTHING = 0, STREAM_SAME = 1, STREAM_FILE = 2, &
        STREAM_PIPE = 3, STREAM_OUTPUT = 4

    integer, parameter, public :: EVENT_NONE = 0, EVENT_DATA = 1, EVENT_CLOSED = 2, &
        EVENT_WRITTEN = 3, EVENT_ENDED = 4, EVENT_WOKEN = 5, EVENT_CHANGED = 6, EVENT_REMOVED = 7, &
        EVENT_RESCAN = 8, EVENT_CONNECTED = 9, EVENT_RESIZED = 10

    type, public :: stream_t
        integer :: kind = STREAM_NOTHING
        type(file_t) :: file = file_t()         ! for STREAM_FILE, read or written from its start
        logical :: append = .false.             ! or always written at its end
    end type stream_t

    type, public :: job_t
        !! What a program is started with. It receives nothing else, except the
        !! caller's environment and working folder where the record has none.
        character(len=:), allocatable :: program    ! a path, or a name that is searched in PATH
        type(string_list_t) :: arguments            ! without the program itself
        character(len=:), allocatable :: name       ! that the program is told as its own. `program`, if not allocated
        type(string_list_t), allocatable :: environment ! NAME=value. The caller's, if not allocated
        type(folder_t) :: folder                    ! working folder. The caller's, if not open
        type(stream_t) :: input = stream_t(STREAM_NOTHING)
        type(stream_t) :: output = stream_t(STREAM_SAME)
        type(stream_t) :: error = stream_t(STREAM_SAME)
        character(len=:), allocatable :: root       ! folder that the program sees as `/`, see `program_start`
        character(len=:), allocatable :: root_folder ! working folder in it
        logical :: terminal = .false.               ! may use the caller's terminal, such as an editor
        type(terminal_size_t), allocatable :: new_terminal  ! gets a new one of this size, see `program_start`
        logical :: leave_descendants = .false.      ! what it started may outlive it, if the system allows it
    end type job_t

    type, public :: pipe_t
        integer(int64) :: handle = NO_HANDLE
    end type pipe_t

    type, public :: program_result_t
        integer :: exit_code = 0                ! 128 + number of the signal, as in a shell
        logical :: stopped = .false.            ! did not end by itself
        logical :: timed_out = .false.          ! was stopped because of the limit of `program_run`
        integer(int64) :: cpu_time = 0          ! nanoseconds, with descendants
        integer(int64) :: peak_memory = 0       ! bytes, of the largest process or of all, as the system counts
    end type program_result_t

    type, public :: program_usage_t
        !! What a running program has used so far. 0 where the system does not say.
        integer(int64) :: user_time = 0         ! nanoseconds, of the program without descendants
                                                ! and without what the system did for it
        integer(int64) :: cpu_time = 0          ! nanoseconds, of all running processes and of what the system
                                                ! did for them. Linux adds the children that have ended
        integer(int64) :: peak_memory = 0       ! bytes, highest use of each running process, added up
        integer(int64) :: written = 0           ! bytes, by all running processes to disks
        integer(int64) :: sent = 0              ! bytes, by all of them to files and pipes of any kind. Linux only
        integer :: blocked = 0                  ! number of a process that waits for a disk or a
                                                ! network drive and cannot be stopped before
    end type program_usage_t

    type, public :: program_t
        !! A started program with the caller's ends of its pipes.
        integer(int64) :: handle = NO_HANDLE
        integer(int64) :: group = NO_HANDLE     ! what stops the descendants too
        integer(int64) :: alert = NO_HANDLE     ! becomes ready at the end
        integer(int64) :: terminal = NO_HANDLE  ! that was made for it
        integer(int64) :: started = 0
        integer(int64) :: report = NO_HANDLE, control = NO_HANDLE   ! of a program with a root of its own
        type(pipe_t) :: input, output, error
        logical :: ended = .false., stopping = .false., leave_descendants = .false.
        type(program_result_t) :: result
        type(program_usage_t) :: usage
    end type program_t

    type, public :: event_t
        integer :: kind = EVENT_NONE
        integer :: tag = 0                      ! as given with the source
        character(len=:), allocatable :: text   ! bytes of EVENT_DATA, name of what changed
        integer :: entry = 0                    ! KIND_... of what changed, 0 if the system does not say
        type(connection_t) :: connection        ! of EVENT_CONNECTED
        integer(int64), allocatable :: memory(:) ! common memory that came with EVENT_DATA, for `shared_open`. FortOS only
        type(status_t) :: status                ! why a stream closed early or nobody was connected
    end type event_t

    integer, parameter, public :: SOURCE_READ = 1, SOURCE_WRITE = 2, SOURCE_PROGRAM = 3, &
        SOURCE_FOLDER = 4, SOURCE_ACCEPT = 5, SOURCE_TERMINAL = 6, SOURCE_RESIZE = 7

    type, public :: source_t
        integer :: kind = 0, tag = 0
        integer(int64) :: handle = NO_HANDLE
        character(len=:), allocatable :: text   ! still to be written, or half an event
        integer(int64) :: done = 0
        logical :: network = .false.            ! a connection, not a pipe
        type(c_ptr) :: operation = c_null_ptr   ! running operation of the system
        integer(int64) :: folder = NO_HANDLE    ! that is watched
        character(len=:), allocatable :: root   ! and its path
        logical :: below = .true.               ! with everything below it
        logical :: attributes = .false.         ! with permissions, owner and times
        type(string_list_t) :: without          ! names in it that are left out
        integer :: id = 0                       ! stays while other sources go
        logical :: gone = .false.               ! ended by itself
    end type source_t

    type, public :: watched_t
        !! On Linux one folder that belongs to a source.
        integer :: number = 0, id = 0           ! of the system and of the source
        integer :: next = 0                     ! further one with the same number
        logical :: above = .false.              ! the one that contains the source's folder
        character(len=:), allocatable :: name   ! in the source's folder, or of it if `above`
    end type watched_t

    type, public :: queue_t
        integer(int64) :: handle = NO_HANDLE, waker = NO_HANDLE
        type(source_t), allocatable :: sources(:), retired(:)
        integer :: n = 0, n_retired = 0, last = 0
        type(event_t), allocatable :: ready(:)  ! one operation can report many changes
        integer :: first = 1, n_ready = 0
        integer(int64) :: watcher = NO_HANDLE   ! on Linux, for all watched folders
        type(watched_t), allocatable :: watched(:)
        integer, allocatable :: watched_at(:)   ! first entry of a number, or 0
        integer :: unused = 0, last_id = 0
    end type queue_t

    public :: is_without, queue_report

contains

    pure logical function is_without(list, name)
        !! Whether the list has `name` or a folder above it. An item "**/x"
        !! stands for x at any depth.
        type(string_list_t), intent(in) :: list
        character(*), intent(in) :: name
        integer :: k, n
        is_without = .true.
        do k = 1, list%n
            n = len(list%items(k)%s)
            if (n > 3) then
                if (list%items(k)%s(1:3) == '**/') then
                    if (index('/' // name // '/', list%items(k)%s(3:) // '/') > 0) return
                    cycle
                end if
            end if
            if (len(name) < n) cycle
            if (name(1:n) /= list%items(k)%s) cycle
            if (len(name) == n) return
            if (name(n + 1:n + 1) == '/') return
        end do
        is_without = .false.
    end function is_without

    subroutine queue_report(queue, index, kind, name, entry, error)
        !! Adds a change, unless it repeats the one before.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index, kind
        character(*), intent(in) :: name
        integer, intent(in), optional :: entry, error
        type(event_t), allocatable :: grown(:)
        integer :: k
        if (is_without(queue%sources(index)%without, name)) return
        if (queue%n_ready >= queue%first) then
            associate (before => queue%ready(queue%n_ready))
                if (before%kind == kind .and. before%tag == queue%sources(index)%tag .and. &
                    len(before%text) == len(name) .and. before%text == name) return
            end associate
        end if
        if (.not. allocated(queue%ready)) allocate (queue%ready(16))
        if (queue%n_ready == size(queue%ready)) then
            allocate (grown(2 * queue%n_ready))
            do k = queue%first, queue%n_ready
                grown(k)%kind = queue%ready(k)%kind
                grown(k)%tag = queue%ready(k)%tag
                grown(k)%entry = queue%ready(k)%entry
                grown(k)%status%system_error = queue%ready(k)%status%system_error
                call move_alloc(queue%ready(k)%text, grown(k)%text)
            end do
            call move_alloc(grown, queue%ready)
        end if
        queue%n_ready = queue%n_ready + 1
        queue%ready(queue%n_ready)%kind = kind
        queue%ready(queue%n_ready)%tag = queue%sources(index)%tag
        queue%ready(queue%n_ready)%text = name
        queue%ready(queue%n_ready)%entry = 0
        if (present(entry)) queue%ready(queue%n_ready)%entry = entry
        queue%ready(queue%n_ready)%status%system_error = 0
        if (present(error)) queue%ready(queue%n_ready)%status%system_error = error
    end subroutine queue_report

end module fortstd_program_types
