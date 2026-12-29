program test_shared
    use iso_fortran_env, only: int8, int64
    use fortstd_status
    use fortstd_shared
    implicit none
    type(shared_memory_t) :: writer, reader
    integer(int8), pointer, contiguous :: pw(:), pr(:)
    type(status_t) :: st
    integer(int64), parameter :: frame_bytes = 8388608_int64
    character(len=*), parameter :: shm_name = '/fortstd-test-shared-frame'

    call shared_create(writer, frame_bytes, shm_name, st)
    if (st%code /= STD_OK) error stop 'shared_create failed: ' // st%message

    call shared_open(reader, shm_name, frame_bytes, .false., st)
    if (st%code /= STD_OK) error stop 'shared_open failed: ' // st%message

    call shared_bytes(writer, pw)
    call shared_bytes(reader, pr)
    if (.not. associated(pw) .or. .not. associated(pr)) error stop 'shared_bytes failed'
    if (size(pw, kind=int64) /= frame_bytes .or. size(pr, kind=int64) /= frame_bytes) error stop 'wrong size'

    pw(1) = 42_int8
    pw(4194304) = -17_int8
    pw(8294400) = 99_int8
    if (pr(1) /= 42_int8 .or. pr(4194304) /= -17_int8 .or. pr(8294400) /= 99_int8) then
        error stop 'shared memory mismatch across views'
    end if

    call shared_close(reader, st)
    if (st%code /= STD_OK) error stop 'reader close failed'
    call shared_close(writer, st)
    if (st%code /= STD_OK) error stop 'writer close failed'

    ! After owner closes (unlinks), opening must fail
    call shared_open(reader, shm_name, frame_bytes, .false., st)
    if (st%code == STD_OK) error stop 'shared_open succeeded after unlink'

    print *, 'test_shared: ok'
end program test_shared
