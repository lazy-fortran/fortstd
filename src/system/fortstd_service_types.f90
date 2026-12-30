module fortstd_service_types
    !! Types shared by the interface for services and its version for each
    !! operating system.
    use fortstd_string, only: string_list_t
    implicit none
    private

    integer, parameter, public :: SERVICE_MISSING = 0, SERVICE_STOPPED = 1, SERVICE_RUNNING = 2, SERVICE_CHANGING = 3

    type, public :: service_t
        !! A program that the system starts, watches and starts again after a
        !! failure.
        character(len=:), allocatable :: name       ! letters, digits, points and hyphens
        character(len=:), allocatable :: title      ! what people read. `name`, if not allocated
        character(len=:), allocatable :: program    ! absolute path. The caller itself, if not allocated
        type(string_list_t) :: arguments
        character(len=:), allocatable :: folder     ! working folder, an absolute path. Not on Windows
        character(len=:), allocatable :: user       ! under whom it runs, if it is for the whole computer. On
                                                    ! Windows an account without a password
        logical :: for_computer = .false.           ! needs the rights of an administrator. Otherwise it belongs to
                                                    ! the user, which Windows does not know
        logical :: without_login = .true.           ! runs before the user logs in and after. Not on macOS
        integer :: pause = 5                        ! seconds from a failure to the next start
        integer :: patience = 60                    ! seconds for a clean stop
    end type service_t

end module fortstd_service_types
