module fortstd_host
    !! The version of the interface for the system that is built for, and the
    !! translation of its error numbers.
    use iso_c_binding, only: c_int, c_null_char
    use fortstd_status
    ! Only the module of the system that is built for has contents. fpm compiles
    ! in the right order for another system too, since no name is behind a macro.
    use fortstd_host_posix
    use fortstd_host_windows
    use fortstd_host_none
    implicit none
    public

contains

    subroutine report(st, number, action, name)
        type(status_t), intent(out) :: st
        integer(c_int), intent(in) :: number
        character(*), intent(in) :: action
        character(*), intent(in), optional :: name
        character(len=:), allocatable :: text
        if (number == 0) return
        call host_error_text(number, text)
        st%code = host_error_code(number)
        st%system_error = number
        if (present(name)) then
            st%message = action // ' ' // name // ': ' // text
        else
            st%message = action // ': ' // text
        end if
    end subroutine report

    logical function usable(name, action, st)
        !! The system would cut a name at a NUL and take another file.
        character(*), intent(in) :: name, action
        type(status_t), intent(out) :: st
        usable = .false.
        if (len(name) == 0) then
            st = status_fail(STD_ERR_NOT_FOUND, action // ': empty name')
        else if (index(name, c_null_char) > 0) then
            st = status_fail(STD_ERR_ARGUMENT, action // ': NUL in the name')
        else
            usable = .true.
        end if
    end function usable

end module fortstd_host
