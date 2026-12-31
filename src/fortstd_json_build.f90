module fortstd_json_build
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use fortstd_number, only: write_number
    use fortstd_string, only: builder_t
    implicit none
    private

    integer, parameter :: MAX_DEPTH = 64

    type, public :: json_builder_t
        type(builder_t) :: buf
        logical :: needs_comma = .false.
        integer :: depth = 0
        logical :: needs_comma_stack(MAX_DEPTH) = .false.
        logical :: in_object_stack(MAX_DEPTH) = .false.
    end type json_builder_t

    public :: json_new, json_object_start, json_object_end
    public :: json_array_start, json_array_end
    public :: json_key, json_value_string, json_value_int
    public :: json_value_real, json_value_bool, json_value_null
    public :: json_key_string, json_key_int, json_key_bool
    public :: json_to_string, json_reset, json_escape_string, json_escape_into

contains

    pure logical function needs_comma(jb)
        type(json_builder_t), intent(in) :: jb
        needs_comma = .false.
        if (jb%depth > 0) needs_comma = jb%needs_comma_stack(jb%depth)
    end function needs_comma

    function json_new() result(jb)
        type(json_builder_t) :: jb
        call jb%buf%clear()
        jb%depth = 0
        jb%needs_comma = .false.
        jb%needs_comma_stack = .false.
        jb%in_object_stack = .false.
    end function json_new

    subroutine json_object_start(jb)
        type(json_builder_t), intent(inout) :: jb
        if (needs_comma(jb)) then
            call jb%buf%add(',')
        end if
        call jb%buf%add('{')
        jb%depth = jb%depth + 1
        jb%needs_comma_stack(jb%depth) = .false.
        jb%in_object_stack(jb%depth) = .true.
    end subroutine json_object_start

    subroutine json_object_end(jb)
        type(json_builder_t), intent(inout) :: jb
        call jb%buf%add('}')
        jb%depth = jb%depth - 1
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_object_end

    subroutine json_array_start(jb)
        type(json_builder_t), intent(inout) :: jb
        if (needs_comma(jb)) then
            call jb%buf%add(',')
        end if
        call jb%buf%add('[')
        jb%depth = jb%depth + 1
        jb%needs_comma_stack(jb%depth) = .false.
        jb%in_object_stack(jb%depth) = .false.
    end subroutine json_array_start

    subroutine json_array_end(jb)
        type(json_builder_t), intent(inout) :: jb
        call jb%buf%add(']')
        jb%depth = jb%depth - 1
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_array_end

    subroutine json_key(jb, name)
        type(json_builder_t), intent(inout) :: jb
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: escaped
        if (needs_comma(jb)) then
            call jb%buf%add(',')
        end if
        call jb%buf%add('"')
        call json_escape_into(name, escaped)
        call jb%buf%add(escaped)
        call jb%buf%add('":')
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .false.
    end subroutine json_key

    subroutine json_value_string(jb, val)
        type(json_builder_t), intent(inout) :: jb
        character(len=*), intent(in) :: val
        character(len=:), allocatable :: escaped
        if (needs_comma(jb) .and. &
            .not. jb%in_object_stack(jb%depth)) then
            call jb%buf%add(',')
        end if
        call jb%buf%add('"')
        call json_escape_into(val, escaped)
        call jb%buf%add(escaped)
        call jb%buf%add('"')
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_value_string

    subroutine json_value_int(jb, val)
        type(json_builder_t), intent(inout) :: jb
        integer, intent(in) :: val
        character(len=24) :: buf
        integer :: n
        if (needs_comma(jb) .and. &
            .not. jb%in_object_stack(jb%depth)) then
            call jb%buf%add(',')
        end if
        call write_number(val, buf, n)
        call jb%buf%add(buf(1:n))
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_value_int

    subroutine json_value_real(jb, val)
        use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
        type(json_builder_t), intent(inout) :: jb
        real(real64), intent(in) :: val
        character(len=24) :: buf
        integer :: n
        if (needs_comma(jb) .and. &
            .not. jb%in_object_stack(jb%depth)) then
            call jb%buf%add(',')
        end if
        if (ieee_is_nan(val) .or. .not. ieee_is_finite(val)) then
            call jb%buf%add('null')
        else
            call write_number(val, buf, n)
            call jb%buf%add(buf(1:n))
        end if
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_value_real

    subroutine json_value_bool(jb, val)
        type(json_builder_t), intent(inout) :: jb
        logical, intent(in) :: val
        if (needs_comma(jb) .and. &
            .not. jb%in_object_stack(jb%depth)) then
            call jb%buf%add(',')
        end if
        if (val) then
            call jb%buf%add('true')
        else
            call jb%buf%add('false')
        end if
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_value_bool

    subroutine json_value_null(jb)
        type(json_builder_t), intent(inout) :: jb
        if (needs_comma(jb) .and. &
            .not. jb%in_object_stack(jb%depth)) then
            call jb%buf%add(',')
        end if
        call jb%buf%add('null')
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_value_null

    subroutine json_key_string(jb, key, val)
        type(json_builder_t), intent(inout) :: jb
        character(len=*), intent(in) :: key
        character(len=*), intent(in) :: val
        call json_key(jb, key)
        call json_value_string(jb, val)
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_key_string

    subroutine json_key_int(jb, key, val)
        type(json_builder_t), intent(inout) :: jb
        character(len=*), intent(in) :: key
        integer, intent(in) :: val
        call json_key(jb, key)
        call json_value_int(jb, val)
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_key_int

    subroutine json_key_bool(jb, key, val)
        type(json_builder_t), intent(inout) :: jb
        character(len=*), intent(in) :: key
        logical, intent(in) :: val
        call json_key(jb, key)
        call json_value_bool(jb, val)
        if (jb%depth > 0) jb%needs_comma_stack(jb%depth) = .true.
    end subroutine json_key_bool

    function json_to_string(jb) result(res)
        type(json_builder_t), intent(in) :: jb
        character(len=jb%buf%n) :: res
        res = jb%buf%str()
    end function json_to_string

    subroutine json_reset(jb)
        type(json_builder_t), intent(inout) :: jb
        call jb%buf%clear()
        jb%depth = 0
        jb%needs_comma = .false.
        jb%needs_comma_stack = .false.
        jb%in_object_stack = .false.
    end subroutine json_reset

    pure integer function escaped_length(s) result(n)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: escaped
        call json_escape_into(s, escaped)
        n = len(escaped)
    end function escaped_length

    pure recursive function json_escape_string(s) result(res)
        character(len=*), intent(in) :: s
        character(len=escaped_length(s)) :: res
        character(len=:), allocatable :: escaped
        call json_escape_into(s, escaped)
        res = escaped
    end function json_escape_string

    pure recursive subroutine json_escape_into(s, res)
        !! json_escape_string in one step.
        character(len=*), intent(in) :: s
        character(len=:), allocatable, intent(out) :: res
        integer(int64) :: i, n, pos
        integer :: code

        ! Repeated concatenation copies every prefix and can accumulate large
        ! compiler temporaries. Size the result once, then fill it in place.
        n = len(s, kind=int64)
        do i = 1, len(s, kind=int64)
            select case (iachar(s(i:i)))
            case (34, 92, 8, 12, 10, 13, 9)
                n = n + 1
            case (0:7, 11, 14:31)
                n = n + 5
            end select
        end do
        allocate(character(len=n) :: res)
        pos = 1
        do i = 1, len(s, kind=int64)
            code = iachar(s(i:i))
            select case (code)
            case (34) ! "
                res(pos:pos + 1) = '\"'
            case (92) ! backslash
                res(pos:pos + 1) = '\\'
            case (8) ! backspace
                res(pos:pos + 1) = '\b'
            case (12) ! form feed
                res(pos:pos + 1) = '\f'
            case (10) ! newline
                res(pos:pos + 1) = '\n'
            case (13) ! carriage return
                res(pos:pos + 1) = '\r'
            case (9) ! tab
                res(pos:pos + 1) = '\t'
            case (0:7, 11, 14:31) ! other control chars
                write(res(pos:pos + 5), '(A,Z4.4)') '\u', code
                pos = pos + 6
                cycle
            case default
                res(pos:pos) = s(i:i)
                pos = pos + 1
                cycle
            end select
            pos = pos + 2
        end do
    end subroutine json_escape_into

end module fortstd_json_build
