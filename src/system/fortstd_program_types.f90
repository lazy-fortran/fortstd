module fortstd_program_types
    !! Types and constants shared by the interface for programs and waiting and
    !! its version for each operating system.
    use iso_fortran_env, only: int64
    use iso_c_binding, only: c_ptr, c_null_ptr
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system_types, only: file_t, folder_t, NO_HANDLE
    implicit none
    private

    ! where standard input, output or error of a started program leads
    integer, parameter, public :: STREAM_NOTHING = 0, STREAM_SAME = 1, STREAM_FILE = 2, &
        STREAM_PIPE = 3, STREAM_OUTPUT = 4

    integer, parameter, public :: EVENT_NONE = 0, EVENT_DATA = 1, EVENT_CLOSED = 2, &
        EVENT_WRITTEN = 3, EVENT_ENDED = 4, EVENT_WOKEN = 5

    type, public :: stream_t
        integer :: kind = STREAM_NOTHING
        type(file_t) :: file = file_t()         ! for STREAM_FILE, read or written from its start
        logical :: append = .false.             ! or from its end
    end type stream_t

    type, public :: job_t
        !! What a program is started with. It receives nothing else.
        character(len=:), allocatable :: program    ! a path, or a name that is searched in PATH
        type(string_list_t) :: arguments            ! without the program itself
        type(string_list_t), allocatable :: environment ! NAME=value. The caller's, if not allocated
        type(folder_t) :: folder                    ! working folder. The caller's, if not open
        type(stream_t) :: input = stream_t(STREAM_NOTHING)
        type(stream_t) :: output = stream_t(STREAM_SAME)
        type(stream_t) :: error = stream_t(STREAM_SAME)
        logical :: terminal = .false.               ! may use the caller's terminal, such as an editor
        logical :: leave_descendants = .false.      ! what it started may outlive it
    end type job_t

    type, public :: pipe_t
        integer(int64) :: handle = NO_HANDLE
    end type pipe_t

    type, public :: program_result_t
        integer :: exit_code = 0                ! 128 + number of the signal, as in a shell
        logical :: stopped = .false.            ! did not end by itself
        logical :: timed_out = .false.          ! was stopped because of the limit of `program_run`
        integer(int64) :: cpu_time = 0          ! nanoseconds, with descendants
        integer(int64) :: peak_memory = 0       ! bytes, of the largest of its processes
    end type program_result_t

    type, public :: program_t
        !! A started program with the caller's ends of its pipes.
        integer(int64) :: handle = NO_HANDLE
        integer(int64) :: group = NO_HANDLE     ! what stops the descendants too
        integer(int64) :: alert = NO_HANDLE     ! becomes ready at the end
        type(pipe_t) :: input, output, error
        logical :: ended = .false., stopping = .false., leave_descendants = .false.
        type(program_result_t) :: result
    end type program_t

    type, public :: event_t
        integer :: kind = EVENT_NONE
        integer :: tag = 0                      ! as given with the source
        character(len=:), allocatable :: text   ! bytes of EVENT_DATA
        type(status_t) :: status                ! why a stream closed early
    end type event_t

    integer, parameter, public :: SOURCE_READ = 1, SOURCE_WRITE = 2, SOURCE_PROGRAM = 3

    type, public :: source_t
        integer :: kind = 0, tag = 0
        integer(int64) :: handle = NO_HANDLE
        character(len=:), allocatable :: text   ! still to be written
        integer(int64) :: done = 0
        type(c_ptr) :: operation = c_null_ptr   ! running operation, on Windows
    end type source_t

    type, public :: queue_t
        integer(int64) :: handle = NO_HANDLE, waker = NO_HANDLE
        type(source_t), allocatable :: sources(:), retired(:)
        integer :: n = 0, n_retired = 0, last = 0
    end type queue_t

end module fortstd_program_types
