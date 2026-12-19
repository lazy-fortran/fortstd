program test_base64
    !! Base64 of RFC 4648's test vectors and of bytes above 127.
    use iso_fortran_env, only: int8
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert_equal_str
    use fortstd_bytes, only: base64_encode, str_to_bytes
    implicit none
    type(test_suite_t) :: suite
    character(len=6), parameter :: IN(7) = [character(6) :: "", "f", "fo", "foo", "foob", "fooba", "foobar"]
    character(len=8), parameter :: OUT(7) = [character(8) :: "", "Zg==", "Zm8=", "Zm9v", "Zm9vYg==", &
        "Zm9vYmE=", "Zm9vYmFy"]
    integer :: k
    call test_suite_init(suite, 'fortstd_base64')
    do k = 1, 7
        call test_assert_equal_str(suite, base64_encode(str_to_bytes(trim(IN(k)))), trim(OUT(k)), &
            'base64 of "' // trim(IN(k)) // '"')
    end do
    call test_assert_equal_str(suite, base64_encode([-1_int8, -2_int8, -3_int8]), "//79", "bytes above 127")
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_base64
