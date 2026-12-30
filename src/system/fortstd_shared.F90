module fortstd_shared
    !! Common memory shared between two processes.
    !! POSIX: named shared memory object (shm_open + ftruncate + mmap).
    !! FortOS: kernel common memory handles (operations 54..56, 53, 60).
    use iso_c_binding, only: c_int, c_size_t, c_int64_t, c_ptr, c_null_ptr, c_char, c_null_char, &
        c_associated, c_f_pointer
    use iso_fortran_env, only: int8, int64
    use fortstd_status
    implicit none
    private

    public :: shared_memory_t, shared_create, shared_open, shared_bytes, shared_close

    type :: shared_memory_t
        integer(int64) :: handle = -1
        integer(int64) :: bytes = 0
        type(c_ptr) :: address = c_null_ptr
        logical :: is_owner = .false.
        logical :: is_writable = .false.
        character(len=:), allocatable :: name
    end type shared_memory_t

#ifdef FORTSTD_POSIX
    integer(c_int), parameter :: O_RDONLY = 0, O_RDWR = 2
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: O_CREAT = 512, O_EXCL = 2048
#else
    integer(c_int), parameter :: O_CREAT = 64, O_EXCL = 128
#endif
    integer(c_int), parameter :: PROT_READ = 1, PROT_WRITE = 2, MAP_SHARED = 1
    integer(c_int), parameter :: MODE_RW = 384   ! 0600

    interface
        integer(c_int) function c_shm_open(name, oflag, mode) bind(c, name='shm_open')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int), value :: oflag, mode
        end function c_shm_open

        integer(c_int) function c_shm_unlink(name) bind(c, name='shm_unlink')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*)
        end function c_shm_unlink

        integer(c_int) function c_ftruncate(fd, length) bind(c, name='ftruncate')
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), value :: length
        end function c_ftruncate

        type(c_ptr) function c_mmap(addr, length, prot, flags, fd, offset) bind(c, name='mmap')
            import :: c_ptr, c_size_t, c_int, c_int64_t
            type(c_ptr), value :: addr
            integer(c_size_t), value :: length
            integer(c_int), value :: prot, flags, fd
            integer(c_int64_t), value :: offset
        end function c_mmap

        integer(c_int) function c_munmap(addr, length) bind(c, name='munmap')
            import :: c_int, c_ptr, c_size_t
            type(c_ptr), value :: addr
            integer(c_size_t), value :: length
        end function c_munmap

        integer(c_int) function c_close(fd) bind(c, name='close')
            import :: c_int
            integer(c_int), value :: fd
        end function c_close
    end interface
#endif

#ifdef FORTSTD_FORTOS
    interface
        subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
            import :: int64
            integer(int64), intent(in) :: number, a, b, c, d, e, f
            integer(int64), intent(out) :: result
        end subroutine fortrt_system_call
    end interface
#endif

contains

    subroutine shared_create(mem, bytes, name, st)
        type(shared_memory_t), intent(out) :: mem
        integer(int64), intent(in) :: bytes
        character(*), intent(in) :: name
        type(status_t), intent(out) :: st
        st%code = STD_OK
        if (bytes <= 0) then
            st = status_fail(STD_ERR_ARGUMENT, 'shared_create: size must be positive')
            return
        end if
#ifdef FORTSTD_POSIX
        block
            integer(c_int) :: fd, rc
            type(c_ptr) :: p
            character(len=:), allocatable :: cname
            if (len(name) == 0) then
                st = status_fail(STD_ERR_ARGUMENT, 'shared_create: empty name')
                return
            end if
            if (name(1:1) == '/') then
                cname = name
            else
                cname = '/' // name
            end if
            fd = c_shm_open(cname // c_null_char, ior(O_RDWR, O_CREAT), MODE_RW)
            if (fd < 0) then
                st = status_fail(STD_ERR_IO, 'shared_create: shm_open failed for ' // cname)
                return
            end if
            rc = c_ftruncate(fd, int(bytes, c_int64_t))
            if (rc /= 0) then
                rc = c_close(fd)
                rc = c_shm_unlink(cname // c_null_char)
                st = status_fail(STD_ERR_IO, 'shared_create: ftruncate failed')
                return
            end if
            p = c_mmap(c_null_ptr, int(bytes, c_size_t), ior(PROT_READ, PROT_WRITE), MAP_SHARED, fd, 0_c_int64_t)
            if (.not. c_associated(p) .or. transfer(p, 0_int64) == -1_int64) then
                rc = c_close(fd)
                rc = c_shm_unlink(cname // c_null_char)
                st = status_fail(STD_ERR_IO, 'shared_create: mmap failed')
                return
            end if
            mem%handle = int(fd, int64)
            mem%bytes = bytes
            mem%address = p
            mem%is_owner = .true.
            mem%is_writable = .true.
            mem%name = cname
        end block
#elif defined(FORTSTD_FORTOS)
        block
            integer(int64) :: h, addr, ignored
            call fortrt_system_call(54_int64, 4_int64, bytes, 0_int64, 0_int64, 0_int64, 0_int64, h)
            if (h < 16) then
                st = status_fail(STD_ERR_IO, 'shared_create: FortOS memory create failed')
                return
            end if
            call fortrt_system_call(55_int64, h, 2_int64, 0_int64, 0_int64, 0_int64, 0_int64, addr)
            if (addr == 0) then
                call fortrt_system_call(53_int64, h, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, ignored)
                st = status_fail(STD_ERR_IO, 'shared_create: FortOS memory map failed')
                return
            end if
            mem%handle = h
            mem%bytes = bytes
            mem%address = transfer(addr, mem%address)
            mem%is_owner = .true.
            mem%is_writable = .true.
            mem%name = name
        end block
#else
        st = status_fail(STD_ERR_UNSUPPORTED, 'shared_create: unsupported on this platform')
#endif
    end subroutine shared_create

    subroutine shared_open(mem, name, bytes, writable, st, handle_in)
        type(shared_memory_t), intent(out) :: mem
        character(*), intent(in) :: name
        integer(int64), intent(in) :: bytes
        logical, intent(in) :: writable
        type(status_t), intent(out) :: st
        integer(int64), intent(in), optional :: handle_in
        st%code = STD_OK
        if (bytes <= 0) then
            st = status_fail(STD_ERR_ARGUMENT, 'shared_open: size must be positive')
            return
        end if
#ifdef FORTSTD_POSIX
        block
            integer(c_int) :: fd, flags, prot, rc
            type(c_ptr) :: p
            character(len=:), allocatable :: cname
            if (len(name) == 0) then
                st = status_fail(STD_ERR_ARGUMENT, 'shared_open: empty name')
                return
            end if
            if (name(1:1) == '/') then
                cname = name
            else
                cname = '/' // name
            end if
            flags = merge(O_RDWR, O_RDONLY, writable)
            prot = merge(ior(PROT_READ, PROT_WRITE), PROT_READ, writable)
            fd = c_shm_open(cname // c_null_char, flags, 0_c_int)
            if (fd < 0) then
                st = status_fail(STD_ERR_NOT_FOUND, 'shared_open: shm_open failed for ' // cname)
                return
            end if
            p = c_mmap(c_null_ptr, int(bytes, c_size_t), prot, MAP_SHARED, fd, 0_c_int64_t)
            if (.not. c_associated(p) .or. transfer(p, 0_int64) == -1_int64) then
                rc = c_close(fd)
                st = status_fail(STD_ERR_IO, 'shared_open: mmap failed')
                return
            end if
            mem%handle = int(fd, int64)
            mem%bytes = bytes
            mem%address = p
            mem%is_owner = .false.
            mem%is_writable = writable
            mem%name = cname
        end block
#elif defined(FORTSTD_FORTOS)
        block
            integer(int64) :: h, addr, rights
            if (.not. present(handle_in)) then
                st = status_fail(STD_ERR_ARGUMENT, 'shared_open: FortOS requires handle_in')
                return
            end if
            h = handle_in
            rights = merge(2_int64, 1_int64, writable)
            call fortrt_system_call(55_int64, h, rights, bytes, 0_int64, 0_int64, 0_int64, addr)
            if (addr == 0) then
                st = status_fail(STD_ERR_IO, 'shared_open: no room, or the memory is smaller')
                return
            end if
            mem%handle = h
            mem%bytes = bytes
            mem%address = transfer(addr, mem%address)
            mem%is_owner = .false.
            mem%is_writable = writable
            mem%name = name
        end block
#else
        st = status_fail(STD_ERR_UNSUPPORTED, 'shared_open: unsupported on this platform')
#endif
    end subroutine shared_open

    subroutine shared_bytes(mem, ptr)
        type(shared_memory_t), intent(in) :: mem
        integer(int8), pointer, contiguous, intent(out) :: ptr(:)
        nullify (ptr)
        if (.not. c_associated(mem%address) .or. mem%bytes <= 0) return
        call c_f_pointer(mem%address, ptr, [mem%bytes])
    end subroutine shared_bytes

    subroutine shared_close(mem, st)
        type(shared_memory_t), intent(inout) :: mem
        type(status_t), intent(out) :: st
        st%code = STD_OK
#ifdef FORTSTD_POSIX
        block
            integer(c_int) :: rc
            if (c_associated(mem%address) .and. mem%bytes > 0) then
                rc = c_munmap(mem%address, int(mem%bytes, c_size_t))
            end if
            if (mem%handle >= 0) then
                rc = c_close(int(mem%handle, c_int))
            end if
            if (mem%is_owner .and. allocated(mem%name)) then
                rc = c_shm_unlink(mem%name // c_null_char)
            end if
        end block
#elif defined(FORTSTD_FORTOS)
        block
            integer(int64) :: r, addr
            if (c_associated(mem%address) .and. mem%handle >= 16) then
                addr = transfer(mem%address, 0_int64)
                call fortrt_system_call(56_int64, mem%handle, addr, 0_int64, 0_int64, 0_int64, 0_int64, r)
            end if
            if (mem%handle >= 16) then
                call fortrt_system_call(53_int64, mem%handle, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, r)
            end if
        end block
#endif
        mem%handle = -1
        mem%bytes = 0
        mem%address = c_null_ptr
        mem%is_owner = .false.
        mem%is_writable = .false.
        if (allocated(mem%name)) deallocate (mem%name)
    end subroutine shared_close

end module fortstd_shared
