program test_fortstd
    !! Each part against an independent reference: UTF-8 over every code point
    !! and the malformed classes of Unicode table 3-7, case folding and search,
    !! little- and big-endian fields, the builder against plain concatenation,
    !! hash maps and the stable sort against linear references on random data,
    !! and the committed expansions in src/gen against the templates.
    use iso_fortran_env, only: int8, int32, int64, real64
    use fortstd
    use fortplate, only: fortplate_run
    use fortplate_source, only: line_t
    implicit none
    integer :: failures, checked

    failures = 0
    checked = 0
    call check_utf8()
    call check_fold()
    call check_bytes()
    call check_builder()
    call check_maps()
    call check_vectors_and_sort()
    call check_generated()
    write (*, '(a, i0, a, i0, a)') "fortstd: ", checked, " checks, ", failures, " failures"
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

    function enc(cp) result(s)
        !! Reference encoder, written from the table of byte patterns.
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        if (cp <= 127) then
            s = achar(cp)
        else if (cp <= 2047) then
            s = achar(192 + cp / 64) // achar(128 + mod(cp, 64))
        else if (cp <= 65535) then
            s = achar(224 + cp / 4096) // achar(128 + mod(cp / 64, 64)) // achar(128 + mod(cp, 64))
        else
            s = achar(240 + cp / 262144) // achar(128 + mod(cp / 4096, 64)) // &
                achar(128 + mod(cp / 64, 64)) // achar(128 + mod(cp, 64))
        end if
    end function enc

    subroutine check_utf8()
        integer :: cp, k, got, bad
        character(len=:), allocatable :: s
        bad = 0
        do cp = 0, 1114111
            if (cp >= 55296 .and. cp <= 57343) cycle
            s = enc(cp)
            k = 1
            call utf8_next(s, k, got)
            if (got /= cp .or. k /= len(s) + 1 .or. utf8_encode(cp) /= s) bad = bad + 1
        end do
        call check(bad == 0, "every scalar value decodes and encodes")
        call check(.not. utf8_valid(enc(55296)), "a surrogate is malformed")
        call check(.not. utf8_valid(achar(192) // achar(175)), "overlong C0 is malformed")
        call check(.not. utf8_valid(achar(224) // achar(159) // achar(191)), "overlong E0 9F is malformed")
        call check(.not. utf8_valid(achar(240) // achar(143) // achar(191) // achar(191)), &
            "overlong F0 8F is malformed")
        call check(.not. utf8_valid(achar(244) // achar(144) // achar(128) // achar(128)), &
            "F4 90 beyond U+10FFFF is malformed")
        call check(.not. utf8_valid(achar(245) // achar(128)), "F5 is malformed")
        call check(.not. utf8_valid(achar(128)), "a lone continuation byte is malformed")
        call check(.not. utf8_valid(achar(226) // achar(130)), "a truncated sequence is malformed")
        call check(utf8_valid(enc(65533)), "U+FFFD spelled out is valid")
        call check(utf8_count(enc(72) // enc(228) // enc(8364) // enc(128512)) == 4, "count")
    end subroutine check_utf8

    subroutine check_fold()
        character(len=:), allocatable :: s
        s = "Grüße AUS Österreich, ΣΟΦΙΑ und ПРИВЕТ"
        call check(utf8_fold(s) == "grüße aus österreich, σοφια und привет", "case folding")
        call check(len(utf8_fold(s)) == len(s), "folding keeps byte length")
        call check(utf8_find_fold(s, "österreich") == index(s, "Österreich"), "search ignores case")
        call check(utf8_find_fold(s, "привет") == index(s, "ПРИВЕТ"), "search in Cyrillic")
        call check(utf8_find_fold(s, "nothing") == 0, "search without match")
    end subroutine check_fold

    subroutine check_bytes()
        integer(int8) :: d(8)
        d = int([1, 2, 3, 4, -1, -1, -1, 127], int8)
        call check(u16le(d, 1) == 513, "u16le")
        call check(u32le(d, 1) == 67305985_int64, "u32le")
        call check(u32le(d, 5) == 2147483647_int64, "u32le of FF FF FF 7F")
        call check(u32le(int([-1, -1, -1, -1], int8), 1) == 4294967295_int64, "u32le above 2**31")
        call check(u16be(d, 1) == 258, "u16be")
        call check(u32be(d, 1) == 16909060_int64, "u32be")
        call put_u32le(d, 1, 4294967295_int64)
        call check(all(d(1:4) == -1_int8), "put_u32le")
        call check(bytes_to_str(str_to_bytes("abc" // achar(200))) == "abc" // achar(200), &
            "bytes and strings round-trip")
    end subroutine check_bytes

    subroutine check_builder()
        type(builder_t) :: b
        character(len=:), allocatable :: plain
        integer :: k
        plain = ""
        do k = 1, 3000
            call b%add_int(int(k, int64))
            call b%add(",")
            plain = plain // str(int(k, int64)) // ","
        end do
        call check(b%str() == plain, "builder equals concatenation")
        call b%clear()
        call b%add_real(2.5d0, 4)
        call b%add(" ")
        call b%add_real(-0.125d0, 6)
        call b%add(" ")
        call b%add_real(3d0, 2)
        call check(b%str() == "2.5 -0.125 3", "real formatting")
        call check(replace_all("a&b&c", "&", "&amp;") == "a&amp;b&amp;c", "replace_all")
    end subroutine check_builder

    subroutine check_maps()
        type(str_map_t) :: m
        type(int_map_t) :: im
        integer(int64) :: v, keys(5000)
        integer :: k, bad
        real :: r
        bad = 0
        do k = 1, 5000
            call m%set("key" // str(int(k, int64)), int(k, int64))
        end do
        call m%set("key17", -17_int64)
        do k = 1, 5000
            if (.not. m%get("key" // str(int(k, int64)), v)) bad = bad + 1
            if (k == 17) then
                if (v /= -17) bad = bad + 1
            else if (v /= k) then
                bad = bad + 1
            end if
        end do
        call check(bad == 0, "string map finds every key with its last value")
        call check(.not. m%has("key0") .and. m%count == 5000, "string map misses absent keys")
        bad = 0
        do k = 1, 5000
            call random_number(r)
            keys(k) = int(r * 1.0e9, int64) * 1000_int64 + k
            call im%set(keys(k), int(k, int64))
        end do
        do k = 1, 5000
            if (.not. im%get(keys(k), v)) then
                bad = bad + 1
            else if (v /= k) then
                bad = bad + 1
            end if
        end do
        call check(bad == 0 .and. im%count == 5000, "integer map finds every key")
        call check(.not. im%has(-1_int64), "integer map misses absent keys")
    end subroutine check_maps

    subroutine check_vectors_and_sort()
        type(vec_i64_t) :: v
        type(vec_r64_t) :: w
        integer(int64) :: keys(2000)
        integer, allocatable :: perm(:)
        integer :: k, bad
        real :: r
        do k = 1, 2000
            call random_number(r)
            keys(k) = int(r * 50, int64)
            call v%push(keys(k))
            call w%push(real(keys(k), real64))
        end do
        call check(v%n == 2000 .and. all(v%view() == keys), "vector keeps its elements")
        call sort_index(keys, perm)
        bad = 0
        do k = 2, 2000
            if (keys(perm(k - 1)) > keys(perm(k))) bad = bad + 1
            if (keys(perm(k - 1)) == keys(perm(k)) .and. perm(k - 1) > perm(k)) bad = bad + 1
        end do
        call check(bad == 0, "sort is ordered and stable")
        call sort_index(w%view(), perm)
        call check(all(keys(perm(1:1999)) <= keys(perm(2:2000))), "sort of reals")
    end subroutine check_vectors_and_sort

    subroutine check_generated()
        logical :: ok
        call fortplate_run("check", "src/gen", [line_t("template/vector.f90t"), &
            line_t("template/sort.f90t"), line_t("template/containers.f90t")], ok)
        call check(ok, "src/gen is the expansion of template/")
    end subroutine check_generated

end program test_fortstd
