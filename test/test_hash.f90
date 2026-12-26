program test_hash
    !! SHA-256 of FIPS 180-2 test vectors from a string, a file and a stream
    !! fed in pieces, a file of a directory refused, and FNV-1a of "a".
    use iso_c_binding, only: c_char
    use iso_fortran_env, only: int64
    use fortstd_test, only: test_suite_t, test_suite_init, test_suite_summary, test_suite_exit, &
        test_assert, test_assert_equal_str
    use fortstd_hash, only: sha256_string, sha256_file, sha256_stream_t, sha256_stream_init, &
        sha256_stream_update, sha256_stream_final, fnv1a_string
    use fortstd_system, only: folder_temporary
    implicit none
    character(*), parameter :: ABC = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad", &
        LONG = "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1", &
        MSG = "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
    type(test_suite_t) :: suite
    type(sha256_stream_t) :: stream
    character(len=64) :: hex
    character(len=256) :: tmp
    character(len=:), allocatable :: folder
    character(kind=c_char) :: part(28)
    integer :: ierr, u, k

    call test_suite_init(suite, 'fortstd_hash')
    call test_assert_equal_str(suite, sha256_string("abc"), ABC, "SHA-256 of abc")
    call test_assert_equal_str(suite, sha256_string(MSG), LONG, "SHA-256 of the 448-bit message")
    call sha256_stream_init(stream)
    do k = 0, 1
        part = transfer(MSG(28 * k + 1:28 * k + 28), part)
        call sha256_stream_update(stream, part, 28)
    end do
    call test_assert_equal_str(suite, sha256_stream_final(stream), LONG, "SHA-256 streamed in two pieces")
    call folder_temporary(folder)
    tmp = folder
    open (newunit=u, file=trim(tmp) // "/fortstd-hash.txt", access="stream", form="unformatted", &
        status="replace")
    write (u) "abc"
    close (u)
    call sha256_file(trim(tmp) // "/fortstd-hash.txt", hex, ierr)
    call test_assert(suite, ierr == 0 .and. hex == ABC, "SHA-256 of a file")
    call sha256_file(trim(tmp), hex, ierr)
    call test_assert(suite, ierr /= 0, "a directory is not hashed")
    call test_assert(suite, fnv1a_string("a") == int(z'AF63DC4C8601EC8C', int64), "FNV-1a of a")
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_hash
