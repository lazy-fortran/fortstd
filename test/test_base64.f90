program test_base64
    !! Base64 of RFC 4648's test vectors and of bytes above 127.
    use iso_fortran_env, only: int8
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortstd_bytes, only: base64_encode, base64_decode, str_to_bytes
    implicit none
    type(test_suite_t) :: suite
    character(len=6), parameter :: IN(7) = [character(6) :: "", "f", "fo", "foo", "foob", "fooba", "foobar"]
    character(len=8), parameter :: OUT(7) = [character(8) :: "", "Zg==", "Zm8=", "Zm9v", "Zm9vYg==", &
        "Zm9vYmE=", "Zm9vYmFy"]
    character(len=6), parameter :: WRONG(8) = [character(6) :: "Zg", "Zg=", "Zh==", "Z===", "Zg==Zg", "Zm9=", "Zm-v", "===="]
    character(len=:), allocatable :: bytes
    logical :: is_valid
    integer :: k
    call test_suite_init(suite, 'fortstd_base64')
    do k = 1, 7
        call test_assert_equal_str(suite, base64_encode(str_to_bytes(trim(IN(k)))), trim(OUT(k)), &
            'base64 of "' // trim(IN(k)) // '"')
        call base64_decode(trim(OUT(k)), bytes, is_valid)
        call test_assert(suite, is_valid .and. bytes == trim(IN(k)) .and. len(bytes) == len_trim(IN(k)), &
            'bytes of "' // trim(OUT(k)) // '"')
    end do
    do k = 1, size(WRONG)
        call base64_decode(trim(WRONG(k)), bytes, is_valid)
        call test_assert(suite, .not. is_valid, 'no base64: "' // trim(WRONG(k)) // '"')
    end do
    call base64_decode("//" // char(13) // char(10) // " 79", bytes, is_valid)
    call test_assert(suite, is_valid .and. bytes == char(255) // char(254) // char(253), 'bytes above 127 from two lines')
    call test_assert_equal_str(suite, base64_encode([-1_int8, -2_int8, -3_int8]), "//79", "bytes above 127")
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_base64
