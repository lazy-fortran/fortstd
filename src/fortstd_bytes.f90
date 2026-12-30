module fortstd_bytes
    !! Byte arrays: unsigned little- and big-endian fields held in wider signed
    !! integers, conversion to and from character strings, and whole files.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd_status, only: status_t, status_fail, STD_ERR_IO
    implicit none
    private

    public :: u8, u16le, u32le, u64le, u16be, u32be
    public :: put_u16le, put_u32le, bytes_to_str, str_to_bytes, read_file, write_file, base64_encode, base64_decode

contains

    elemental integer(int32) function u8(b)
        integer(int8), intent(in) :: b
        u8 = iand(int(b, int32), 255_int32)
    end function u8

    pure integer(int32) function u16le(d, k)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        u16le = ior(u8(d(k)), ishft(u8(d(k + 1)), 8))
    end function u16le

    pure integer(int64) function u32le(d, k)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        u32le = ior(ior(int(u8(d(k)), int64), ishft(int(u8(d(k + 1)), int64), 8)), &
            ior(ishft(int(u8(d(k + 2)), int64), 16), ishft(int(u8(d(k + 3)), int64), 24)))
    end function u32le

    pure integer(int64) function u64le(d, k)
        !! Values above 2**63 - 1 are not representable and come out negative.
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        u64le = ior(u32le(d, k), ishft(u32le(d, k + 4), 32))
    end function u64le

    pure integer(int32) function u16be(d, k)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        u16be = ior(ishft(u8(d(k)), 8), u8(d(k + 1)))
    end function u16be

    pure integer(int64) function u32be(d, k)
        integer(int8), intent(in) :: d(:)
        integer, intent(in) :: k
        u32be = ior(ior(ishft(int(u8(d(k)), int64), 24), ishft(int(u8(d(k + 1)), int64), 16)), &
            ior(ishft(int(u8(d(k + 2)), int64), 8), int(u8(d(k + 3)), int64)))
    end function u32be

    pure subroutine put_u16le(d, k, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: k
        integer(int64), intent(in) :: v
        d(k) = to_i8(iand(v, 255_int64))
        d(k + 1) = to_i8(iand(ishft(v, -8), 255_int64))
    end subroutine put_u16le

    pure subroutine put_u32le(d, k, v)
        integer(int8), intent(inout) :: d(:)
        integer, intent(in) :: k
        integer(int64), intent(in) :: v
        integer :: j
        do j = 0, 3
            d(k + j) = to_i8(iand(ishft(v, -8 * j), 255_int64))
        end do
    end subroutine put_u32le

    elemental integer(int8) function to_i8(v)
        integer(int64), intent(in) :: v
        if (v > 127) then
            to_i8 = int(v - 256, int8)
        else
            to_i8 = int(v, int8)
        end if
    end function to_i8

    pure function bytes_to_str(d) result(s)
        integer(int8), intent(in) :: d(:)
        character(len=size(d)) :: s
        integer :: k
        do k = 1, size(d)
            s(k:k) = achar(u8(d(k)))
        end do
    end function bytes_to_str

    pure function str_to_bytes(s) result(d)
        character(*), intent(in) :: s
        integer(int8) :: d(len(s))
        integer :: k
        do k = 1, len(s)
            d(k) = to_i8(int(iachar(s(k:k)), int64))
        end do
    end function str_to_bytes

    subroutine read_file(path, d, st)
        character(*), intent(in) :: path
        integer(int8), allocatable, intent(out) :: d(:)
        type(status_t), intent(out) :: st
        integer :: u, n, ios
        open (newunit=u, file=path, access='stream', form='unformatted', status='old', &
            action='read', iostat=ios)
        if (ios /= 0) then
            allocate (d(0))
            st = status_fail(STD_ERR_IO, "cannot open " // path)
            return
        end if
        inquire (unit=u, size=n)
        allocate (d(max(n, 0)))
        if (n > 0) read (u, iostat=ios) d
        close (u)
        if (ios /= 0) st = status_fail(STD_ERR_IO, "cannot read " // path)
    end subroutine read_file

    subroutine write_file(path, d, st)
        character(*), intent(in) :: path
        integer(int8), intent(in) :: d(:)
        type(status_t), intent(out) :: st
        integer :: u, ios
        open (newunit=u, file=path, access='stream', form='unformatted', status='replace', &
            action='write', iostat=ios)
        if (ios /= 0) then
            st = status_fail(STD_ERR_IO, "cannot create " // path)
            return
        end if
        write (u, iostat=ios) d
        close (u)
        if (ios /= 0) st = status_fail(STD_ERR_IO, "cannot write " // path)
    end subroutine write_file

    pure function base64_encode(bytes) result(text)
        !! Bytes in base64 (RFC 4648) with padding, without line breaks.
        integer(int8), intent(in) :: bytes(:)
        character(len=:), allocatable :: text
        character(len=64), parameter :: ALPHABET = &
            "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
        integer :: n, k, j, w, left
        n = size(bytes)
        allocate (character(len=4 * ((n + 2) / 3)) :: text)
        j = 1
        do k = 1, n, 3
            left = min(3, n - k + 1)
            w = ishft(u8(bytes(k)), 16)
            if (left > 1) w = ior(w, ishft(u8(bytes(k + 1)), 8))
            if (left > 2) w = ior(w, u8(bytes(k + 2)))
            text(j:j) = ALPHABET(iand(ishft(w, -18), 63) + 1:iand(ishft(w, -18), 63) + 1)
            text(j + 1:j + 1) = ALPHABET(iand(ishft(w, -12), 63) + 1:iand(ishft(w, -12), 63) + 1)
            text(j + 2:j + 2) = "="
            text(j + 3:j + 3) = "="
            if (left > 1) text(j + 2:j + 2) = ALPHABET(iand(ishft(w, -6), 63) + 1:iand(ishft(w, -6), 63) + 1)
            if (left > 2) text(j + 3:j + 3) = ALPHABET(iand(w, 63) + 1:iand(w, 63) + 1)
            j = j + 4
        end do
    end function base64_encode

    pure subroutine base64_decode(text, bytes, is_valid)
        !! The bytes of a text in base64 as a text. Blanks, tabs and ends of
        !! lines are skipped. Padding must be there, and unused bits must be 0.
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: bytes
        logical, intent(out) :: is_valid
        character(len=64), parameter :: ALPHABET = &
            "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
        integer :: i, digits, n, padding, value, w
        allocate (character(len=3 * (len(text) / 4)) :: bytes)
        is_valid = .false.
        digits = 0
        padding = 0
        n = 0
        w = 0
        do i = 1, len(text)
            select case (iachar(text(i:i)))
            case (9, 10, 13, 32)
                cycle
            end select
            value = 0
            if (text(i:i) == "=") then
                padding = padding + 1
            else
                value = index(ALPHABET, text(i:i)) - 1
                if (value < 0 .or. padding > 0) return
            end if
            w = 64 * w + value
            digits = digits + 1
            if (digits < 4) cycle
            if (padding > 2 .or. iand(w, 256**padding - 1) /= 0) return
            bytes(n + 1:n + 3) = char(ishft(w, -16)) // char(iand(ishft(w, -8), 255)) // char(iand(w, 255))
            n = n + 3 - padding
            digits = 0
            w = 0
        end do
        is_valid = digits == 0 .and. padding <= 2
        if (is_valid) bytes = bytes(1:n)
    end subroutine base64_decode

end module fortstd_bytes
