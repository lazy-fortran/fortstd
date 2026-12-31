module fortstd_utf8
    !! UTF-8 in default character strings: decoding by Unicode table 3-7,
    !! encoding, and simple case folding for Latin, Greek and Cyrillic letters,
    !! which keeps every character at its byte length, so positions in a folded
    !! string are positions in the original.
    implicit none
    private

    integer, parameter, public :: REPLACEMENT = 65533

    public :: utf8_next, utf8_encode, utf8_valid, utf8_count, utf8_lower, utf8_upper, utf8_fold, utf8_find_fold
    public :: fold_cp, upper_cp

contains

    pure subroutine utf8_next(s, k, cp)
        !! Code point at byte `k`, and `k` advanced past it. A malformed
        !! sequence gives U+FFFD and advances by its maximal valid prefix (at
        !! least one byte).
        character(*), intent(in) :: s
        integer, intent(inout) :: k
        integer, intent(out) :: cp
        integer :: b0, b, n, lo, hi, j
        b0 = iachar(s(k:k))
        if (b0 < 128) then
            cp = b0
            k = k + 1
            return
        end if
        lo = 128
        hi = 191
        if (b0 >= 194 .and. b0 <= 223) then
            n = 1
            cp = iand(b0, 31)
        else if (b0 >= 224 .and. b0 <= 239) then
            n = 2
            cp = iand(b0, 15)
            if (b0 == 224) lo = 160
            if (b0 == 237) hi = 159
        else if (b0 >= 240 .and. b0 <= 244) then
            n = 3
            cp = iand(b0, 7)
            if (b0 == 240) lo = 144
            if (b0 == 244) hi = 143
        else
            cp = REPLACEMENT
            k = k + 1
            return
        end if
        do j = 1, n
            if (k + j > len(s)) then
                cp = REPLACEMENT
                k = k + j
                return
            end if
            b = iachar(s(k + j:k + j))
            if (b < lo .or. b > hi) then
                cp = REPLACEMENT
                k = k + j
                return
            end if
            lo = 128
            hi = 191
            cp = ior(ishft(cp, 6), iand(b, 63))
        end do
        k = k + n + 1
    end subroutine utf8_next

    pure integer function encoded_length(cp) result(n)
        integer, intent(in) :: cp
        n = 3
        if (cp >= 0 .and. cp < 2048) n = 2
        if (cp >= 0 .and. cp < 128) n = 1
        if (cp >= 65536 .and. cp <= 1114111) n = 4
    end function encoded_length

    pure function utf8_encode(cp) result(s)
        !! UTF-8 bytes of a code point (U+FFFD for surrogates and values out of range).
        integer, intent(in) :: cp
        character(len=encoded_length(cp)) :: s
        integer :: c
        c = cp
        if (c < 0 .or. c > 1114111 .or. (c >= 55296 .and. c <= 57343)) c = REPLACEMENT
        if (c < 128) then
            s = achar(c)
        else if (c < 2048) then
            s = achar(ior(192, ishft(c, -6))) // achar(ior(128, iand(c, 63)))
        else if (c < 65536) then
            s = achar(ior(224, ishft(c, -12))) // achar(ior(128, iand(ishft(c, -6), 63))) // &
                achar(ior(128, iand(c, 63)))
        else
            s = achar(ior(240, ishft(c, -18))) // achar(ior(128, iand(ishft(c, -12), 63))) // &
                achar(ior(128, iand(ishft(c, -6), 63))) // achar(ior(128, iand(c, 63)))
        end if
    end function utf8_encode

    pure logical function utf8_valid(s)
        character(*), intent(in) :: s
        integer :: k, cp, before
        utf8_valid = .true.
        k = 1
        do while (k <= len(s))
            before = k
            call utf8_next(s, k, cp)
            if (cp == REPLACEMENT) then
                ! U+FFFD itself is valid when spelled out
                if (k - before /= 3 .or. s(before:k - 1) /= achar(239) // achar(191) // achar(189)) then
                    utf8_valid = .false.
                    return
                end if
            end if
        end do
    end function utf8_valid

    pure integer function utf8_count(s) result(n)
        !! Number of code points.
        character(*), intent(in) :: s
        integer :: k, cp
        n = 0
        k = 1
        do while (k <= len(s))
            call utf8_next(s, k, cp)
            n = n + 1
        end do
    end function utf8_count

    pure integer function fold_cp(cp) result(f)
        !! Simple case folding of capital letters in ASCII, Latin-1, Latin
        !! Extended-A, Greek and Cyrillic, each to a letter of the same byte length.
        integer, intent(in) :: cp
        f = cp
        if (cp >= 65 .and. cp <= 90) then
            f = cp + 32
        else if (cp >= 192 .and. cp <= 222 .and. cp /= 215) then
            f = cp + 32
        else if (cp >= 256 .and. cp <= 311 .and. cp /= 304) then
            if (mod(cp, 2) == 0) f = cp + 1
        else if (cp >= 313 .and. cp <= 328) then
            if (mod(cp, 2) == 1) f = cp + 1
        else if (cp >= 330 .and. cp <= 375) then
            if (mod(cp, 2) == 0) f = cp + 1
        else if (cp == 376) then
            f = 255
        else if (cp >= 377 .and. cp <= 382) then
            if (mod(cp, 2) == 1) f = cp + 1
        else if (cp >= 913 .and. cp <= 939 .and. cp /= 930) then
            f = cp + 32
        else if (cp >= 1040 .and. cp <= 1071) then
            f = cp + 32
        else if (cp >= 1024 .and. cp <= 1039) then
            f = cp + 80
        end if
    end function fold_cp

    pure integer function upper_cp(cp) result(u)
        !! The capital letter that `fold_cp` turns into this one, otherwise `cp`. The Greek
        !! sigma at the end of a word becomes the same capital as the other one.
        integer, intent(in) :: cp
        u = cp
        if (cp >= 97 .and. cp <= 122) then
            u = cp - 32
        else if (cp >= 224 .and. cp <= 254 .and. cp /= 247) then
            u = cp - 32
        else if (cp == 255) then
            u = 376
        else if (cp >= 256 .and. cp <= 382) then
            if (fold_cp(cp - 1) == cp) u = cp - 1
        else if (cp == 962) then
            u = 931
        else if (cp >= 945 .and. cp <= 971) then
            u = cp - 32
        else if (cp >= 1072 .and. cp <= 1103) then
            u = cp - 32
        else if (cp >= 1104 .and. cp <= 1119) then
            u = cp - 80
        end if
    end function upper_cp

    function utf8_lower(s) result(t)
        !! Latin, Greek and Cyrillic letters in lower case, byte for byte the same length.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        t = mapped(s, fold_cp)
    end function utf8_lower

    function utf8_upper(s) result(t)
        !! Latin, Greek and Cyrillic letters as capitals, byte for byte the same length.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        t = mapped(s, upper_cp)
    end function utf8_upper

    function utf8_fold(s) result(t)
        !! For comparison without regard to case.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        t = mapped(s, fold_cp)
    end function utf8_fold

    function mapped(s, letter) result(t)
        character(*), intent(in) :: s
        interface
            pure integer function letter(cp)
                integer, intent(in) :: cp
            end function letter
        end interface
        character(len=len(s)) :: t
        integer :: k, before, cp, other
        t = s
        k = 1
        do while (k <= len(s))
            before = k
            call utf8_next(s, k, cp)
            other = letter(cp)
            if (other /= cp) t(before:k - 1) = utf8_encode(other)
        end do
    end function mapped

    integer function utf8_find_fold(haystack, needle, from) result(at)
        !! Byte position of the first match of `needle` at or after `from`,
        !! ignoring case; 0 if none.
        character(*), intent(in) :: haystack, needle
        integer, intent(in), optional :: from
        character(len=:), allocatable :: h, n
        integer :: start, j
        start = 1
        if (present(from)) start = max(1, from)
        at = 0
        if (len(needle) == 0 .or. start > len(haystack)) return
        h = utf8_fold(haystack)
        n = utf8_fold(needle)
        j = index(h(start:), n)
        if (j > 0) at = start + j - 1
    end function utf8_find_fold

end module fortstd_utf8
