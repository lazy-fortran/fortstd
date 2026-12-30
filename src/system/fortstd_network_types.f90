module fortstd_network_types
    !! Types and constants shared by the interface for the network and its
    !! version for each operating system.
    use iso_fortran_env, only: int64
    use fortstd_system_types, only: NO_HANDLE, file_t
    implicit none
    private

    type, public :: connection_t
        !! Bytes in both directions, to a program here or on another computer.
        integer(int64) :: handle = NO_HANDLE
    end type connection_t

    type, public :: datagrams_t
        !! A port that sends to and receives from any other one, without a
        !! connection. A message arrives whole, or not at all.
        integer(int64) :: handle = NO_HANDLE
        integer :: port = 0
        integer :: family = 0                   ! of addresses, as the system numbers it
    end type datagrams_t

    type, public :: listener_t
        integer(int64) :: handle = NO_HANDLE
        integer :: port = 0
        character(len=:), allocatable :: name   ! of local connections
        type(file_t) :: lock = file_t()         ! that keeps this name
    end type listener_t

    ! beside the error numbers of the system, which are positive
    integer, parameter, public :: NET_UNKNOWN_HOST = -1, NET_LATE = -2, NET_NOBODY = -3, NET_UNSAID = -4, &
        NET_ASK_LATER = -5
    integer, parameter, public :: LONGEST_NAME = 103    ! of local connections, in bytes

end module fortstd_network_types
