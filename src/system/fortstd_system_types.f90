module fortstd_system_types
    !! Types and constants shared by the system interface and its version for
    !! each operating system.
    use iso_fortran_env, only: int8, int64
    implicit none
    private

    integer, parameter, public :: KIND_FILE = 1, KIND_FOLDER = 2, KIND_LINK = 3, KIND_OTHER = 4

    integer, parameter, public :: OPEN_READ = 1, OPEN_WRITE = 2, OPEN_READ_WRITE = 3
    ! what `file_open` does with a name that exists or does not exist
    integer, parameter, public :: MUST_EXIST = 0, CREATE_IF_MISSING = 1, CREATE_OR_EMPTY = 2, &
        MUST_CREATE = 3

    integer, parameter, public :: CAN_USE_FILES = 1, CAN_LINK = 2, CAN_SET_PERMISSIONS = 3, &
        CAN_START_PROGRAMS = 4, CAN_MAP_FILES = 5, CAN_USE_THREADS = 6, CAN_SYNC_DISK = 7, &
        CAN_USE_NETWORK = 8, CAN_CONFINE = 9, CAN_USE_TERMINAL = 10

    integer(int64), parameter, public :: NO_HANDLE = -1

    type, public :: file_t
        integer(int64) :: handle = NO_HANDLE
    end type file_t

    type, public :: file_map_t
        !! The content of a file in memory, for reading only.
        integer(int8), pointer, contiguous :: bytes(:) => null()
    end type file_map_t

    type, public :: folder_t
        !! An open folder. Names given together with it start there.
        integer(int64) :: handle = NO_HANDLE
        character(len=:), allocatable :: path   ! for systems that cannot start at a handle
    end type folder_t

    type, public :: file_info_t
        integer :: kind = 0
        integer(int64) :: size = 0              ! bytes
        integer(int64) :: occupied = 0          ! bytes on the disk, 0 if the system does not say
        integer(int64) :: modified = 0          ! nanoseconds since 1970, UTC
        integer(int64) :: changed = 0           ! the same for content or attributes
        integer :: permissions = 0              ! POSIX bits, for example int(o'644')
        integer(int64) :: owner = 0             ! user number, 0 on Windows
        integer(int64) :: links = 0
        integer(int64) :: device = 0, id = 0    ! together they identify the file
        logical :: hidden = .false.             ! by its attributes, which only Windows has
    end type file_info_t

end module fortstd_system_types
