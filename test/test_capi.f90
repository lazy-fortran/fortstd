program test_capi
    !! Handles opened, used and closed in two tables: a closed handle, the
    !! other table's handle and made-up numbers are refused with an error;
    !! a reopened slot gets a new handle; C strings converted both ways, a
    !! long text cut to the buffer with its NUL.
    use iso_c_binding, only: c_char, c_null_char, c_size_t, c_int
    use fortstd, only: handle_table_t, HANDLE_NONE, c_string, c_copy_out
    implicit none
    integer :: failures = 0, checked = 0
    type(handle_table_t) :: a, b
    integer(c_int) :: h1, h2, h3, hb
    integer :: s1, s2, s3, sb
    character(kind=c_char) :: buf(8)
    integer(c_size_t) :: needed

    h1 = a%open(s1)
    h2 = a%open(s2)
    hb = b%open(sb)
    call check(h1 /= HANDLE_NONE .and. h2 /= h1 .and. s1 /= s2, "two handles, two slots")
    call check(a%slot(h1) == s1 .and. a%slot(h2) == s2 .and. b%slot(hb) == sb, "handles give their slots")
    sb = a%slot(hb)
    call check(sb == 0 .and. len(a%error(HANDLE_NONE)) > 0, "the other table's handle refused")
    call check(a%slot(0_c_int) == 0 .and. a%slot(-5_c_int) == 0 .and. a%slot(123456789_c_int) == 0, &
        "made-up handles refused")
    call a%fail(h2, "broken")
    call check(a%error(h2) == "broken" .and. a%error(h1) == "", "an error kept by its handle")
    call check(a%close(h1) .and. a%count() == 1, "a handle closed")
    call check(a%slot(h1) == 0 .and. .not. a%close(h1), "a closed handle refused")
    h3 = a%open(s3)
    call check(s3 == s1 .and. h3 /= h1 .and. a%slot(h1) == 0 .and. a%slot(h3) == s3, &
        "a reused slot gets a new handle")
    call check(c_string(["a", "b", "c", c_null_char]) == "abc", "a C string read")
    call c_copy_out("hello world", buf, 8_c_size_t, needed)
    call check(needed == 12 .and. all(buf(1:7) == ["h", "e", "l", "l", "o", " ", "w"]) .and. buf(8) == c_null_char, &
        "a text cut to the buffer with its NUL")
    write (*, '(a, i0, a, i0, a)') "capi: ", checked, " checks, ", failures, " failures"
    if (failures > 0) error stop 1

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        checked = checked + 1
        if (ok) return
        failures = failures + 1
        write (*, '(a)') "FAIL: " // what
    end subroutine check

end program test_capi
