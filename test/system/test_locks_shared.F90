! The program gives itself the kind of file system, because BeeGFS is rarely at
! hand. Only Linux has the call.
integer(c_int) function fstatfs(fd, about) bind(C, name='fstatfs')
    use, intrinsic :: iso_c_binding, only: c_int, c_long
    integer(c_int), value :: fd
    integer(c_long), intent(inout) :: about(*)
    character(len=8) :: kind
    call get_environment_variable('FAKE_KIND', kind)
    fstatfs = merge(0_c_int, -1_c_int, fd >= 0)
    read (kind, '(z8)') about(1)
end function fstatfs

program test_locks_shared
    use fortstd_status, only: status_t
    use fortstd_system, only: folder_locks_shared, system_name, system_set_variable
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, test_suite_summary, &
        test_suite_exit
    implicit none
    type(test_suite_t) :: suite
    type(status_t) :: status
    logical :: shared

    call test_suite_init(suite, 'locks_shared')
    if (system_name() == 'linux') then
        call system_set_variable('FAKE_KIND', '19830326', status)
        call folder_locks_shared('.', shared, status)
        call test_assert(suite, status%ok() .and. .not. shared, 'BeeGFS')
        call system_set_variable('FAKE_KIND', '6969', status)
        call folder_locks_shared('.', shared, status)
        call test_assert(suite, status%ok() .and. shared, 'NFS')
    end if
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_locks_shared
