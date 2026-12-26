program test_number
    !! Against `strtod` of the C library, not `strtof`, which rounds twice on Windows, and for given numbers of
    !! digits against the formatted output of the Fortran run-time library.
    use, intrinsic :: iso_c_binding, only: c_char, c_double, c_null_char, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    use fortstd_number, only: read_number, write_fixed, write_number, write_scientific
    use fortstd_string, only: str
    use fortstd_test, only: test_assert, test_assert_equal_str, test_suite_exit, &
        test_suite_init, test_suite_summary, test_suite_t
    implicit none

    interface
        real(c_double) function strtod(text, last) bind(c)
            import :: c_char, c_double, c_ptr
            character(kind=c_char), intent(in) :: text(*)
            type(c_ptr), value :: last
        end function strtod
    end interface

    integer, parameter :: DRAWS = 50000
    type(test_suite_t) :: suite
    integer(int64) :: state = 88172645463325252_int64

    call test_suite_init(suite, 'fortstd_number')
    call test_integers()
    call test_layout()
    call test_shortest()
    call test_shortest_single()
    call test_decimals()
    call test_exact_decimals()
    call test_reading()
    call test_middles()
    call test_refusals()
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    !> xorshift64 (Marsaglia 2003), all bit patterns except zero.
    integer(int64) function draw()
        state = ieor(state, shiftl(state, 13))
        state = ieor(state, shiftr(state, 7))
        state = ieor(state, shiftl(state, 17))
        draw = state
    end function draw

    subroutine check(right, what, text)
        !! Silent for the many right cases.
        logical, intent(in) :: right
        character(*), intent(in) :: what, text
        if (.not. right) call test_assert(suite, .false., what//': '//text)
    end subroutine check

    subroutine test_integers()
        !! Around every power of ten and of two, both ends of the range, and drawn ones.
        integer(int64) :: x
        integer :: k, d
        do k = 0, 18
            do d = -2, 2
                call one_integer(10_int64**k + d)
                call one_integer(-(10_int64**k) + d)
            end do
        end do
        do k = 0, 62
            do d = -2, 2
                call one_integer(2_int64**k + d)
                call one_integer(-(2_int64**k) + d)
            end do
        end do
        do d = 0, 100000
            call one_integer(int(d, int64))
        end do
        do k = 0, 3
            call one_integer(huge(x) - k)
            call one_integer(-huge(x) - 1 + k)
        end do
        do k = 1, DRAWS
            x = draw()
            call one_integer(x/shiftl(1_int64, int(iand(draw(), 63_int64))))
        end do
        call test_assert_equal_str(suite, '-2147483648', str(-huge(1_int32) - 1), &
            'smallest 32-bit integer')
        call test_assert(suite, .true., 'integers')
    end subroutine test_integers

    subroutine one_integer(x)
        integer(int64), intent(in) :: x
        character(len=24) :: text, reference
        integer(int64) :: back
        integer(int32) :: short
        integer :: n
        logical :: ok, fits
        write (reference, '(i0)') x
        call write_number(x, text, n)
        call check(text(1:n) == reference, 'integer', reference)
        call read_number(reference, back, ok)
        call check(ok .and. back == x, 'integer read', reference)
        fits = x >= -2147483648_int64 .and. x <= 2147483647_int64
        call read_number(reference, short, ok)
        call check(ok .eqv. fits, '32-bit integer', reference)
        if (fits) call check(short == x, '32-bit integer read', reference)
    end subroutine one_integer

    subroutine test_layout()
        character(len=3) :: short
        integer :: n
        real(real64) :: zero
        zero = 0
        call test_assert_equal_str(suite, '0.0', str(0.0_real64), 'zero')
        call test_assert_equal_str(suite, '-0.0', str(-zero), 'negative zero')
        call test_assert_equal_str(suite, '0.1', str(0.1_real64), '0.1')
        call test_assert_equal_str(suite, '0.1', str(0.1_real32), '0.1 single')
        call test_assert_equal_str(suite, '-123.456', str(-123.456_real64), 'point inside')
        call test_assert_equal_str(suite, '100.0', str(100.0_real64), '100')
        call test_assert_equal_str(suite, '0.000015', str(1.5e-5_real64), '1.5e-5')
        call test_assert_equal_str(suite, '1.5e-6', str(1.5e-6_real64), '1.5e-6')
        call test_assert_equal_str(suite, '9007199254740992.0', &
            str(2.0_real64**53), '2**53')
        call test_assert_equal_str(suite, '1e16', str(1e16_real64), '1e16')
        call test_assert_equal_str(suite, '5e-324', str(transfer(1_int64, zero)), &
            'smallest number')
        call test_assert_equal_str(suite, '-2.2250738585072014e-308', &
            str(-tiny(zero)), 'longest text')
        call test_assert_equal_str(suite, '1.7976931348623157e308', str(huge(zero)), &
            'largest number')
        call test_assert_equal_str(suite, '-Infinity', &
            str(transfer(-4503599627370496_int64, zero)), 'infinity')
        call test_assert_equal_str(suite, 'NaN', &
            str(transfer(-2251799813685248_int64, zero)), 'not a number')
        call write_number(100.0_real64, short, n)
        call test_assert(suite, n == 0, 'no place for 100.0')
        call write_number(1234, short, n)
        call test_assert(suite, n == 0, 'no place for 1234')
        call write_fixed(12.0_real64, 1, short, n)
        call test_assert(suite, n == 0, 'no place for 12.0')
        call write_scientific(1.0_real64, 0, short, n)
        call test_assert(suite, n == 0, 'no place for 1e+00')
    end subroutine test_layout

    subroutine test_shortest()
        !! Every power of two and its neighbours, integers, short decimals, and any bits.
        integer(int64) :: bits
        integer :: k, d
        real(real64) :: x
        do k = 0, 2046
            do d = -1, 1
                bits = max(1_int64, shiftl(int(k, int64), 52) + d)
                call one_shortest(transfer(bits, x))
            end do
        end do
        do k = 1, DRAWS
            call one_shortest(transfer(draw(), x))
            call one_shortest(real(shiftr(draw(), 40), real64))
            call one_shortest(real(shiftr(draw(), 44), real64)/1000)
        end do
        call test_assert(suite, .true., 'shortest digits')
    end subroutine test_shortest

    subroutine one_shortest(x)
        real(real64), intent(in) :: x
        character(len=24) :: text
        character(len=40) :: reference
        character(len=17) :: digits
        integer :: n, count
        integer(int64) :: bits
        real(real64) :: back
        logical :: ok
        bits = transfer(x, bits)
        if (iand(shiftr(bits, 52), 2047_int64) == 2047) return
        call write_number(x, text, n)
        call check(transfer(strtod(text(1:n)//c_null_char, c_null_ptr), bits) == bits, &
            'shortest read by strtod', text(1:n))
        call read_number(text(1:n), back, ok)
        call check(ok .and. transfer(back, bits) == transfer(x, bits), 'shortest', text(1:n))
        ! the number just above a power of two has more room on one side
        if (iand(bits, 4503599627370495_int64) == 0) return
        call significant(text(1:n), digits, count)
        call check(digits(1:count) == rounded(x, count), 'closest digits', text(1:n))
        if (count == 1) return
        write (reference, '(es40.'//achar(48 + (count - 2)/10)//achar(48 + mod(count - 2, 10)) &
            //'e3)') x
        call check(strtod(reference//c_null_char, c_null_ptr) /= x, 'fewest digits', text(1:n))
    end subroutine one_shortest

    subroutine test_shortest_single()
        !! Every 997th number of this kind.
        integer(int64) :: bits
        real(real32) :: x, back
        character(len=24) :: text
        character(len=17) :: digits
        integer :: n, count
        logical :: ok
        do bits = 1, 2139095039_int64, 997
            x = transfer(int(bits, int32), x)
            call write_number(x, text, n)
            call check(single_reference(text(1:n)) == x, 'single by strtod', &
                text(1:n))
            call read_number(text(1:n), back, ok)
            call check(ok .and. back == x, 'single', text(1:n))
            if (iand(bits, 8388607_int64) == 0) cycle
            call significant(text(1:n), digits, count)
            call check(digits(1:count) == rounded(real(x, real64), count), 'closest digits', &
                text(1:n))
            if (count > 1) then
                call significant_text(x, count - 1, ok)
                call check(.not. ok, 'fewest digits', text(1:n))
            end if
        end do
        call test_assert(suite, .true., 'shortest digits of single precision')
    end subroutine test_shortest_single

    subroutine significant_text(x, count, same)
        !! Whether `count` digits already give x.
        real(real32), intent(in) :: x
        integer, intent(in) :: count
        logical, intent(out) :: same
        character(len=30) :: text
        write (text, '(es30.'//achar(47 + count)//'e3)') x
        same = single_reference(text) == x
    end subroutine significant_text

    subroutine significant(text, digits, count)
        !! The digits of a number without the zeros at both ends.
        character(*), intent(in) :: text
        character(*), intent(out) :: digits
        integer, intent(out) :: count
        integer :: i
        count = 0
        digits = ' '
        do i = 1, len(text)
            if (text(i:i) == 'e') exit
            if (scan(text(i:i), '0123456789') == 0) cycle
            if (count == 0 .and. text(i:i) == '0') cycle
            count = count + 1
            digits(min(count, len(digits)):min(count, len(digits))) = text(i:i)
        end do
        count = min(count, len(digits))
        do while (digits(count:count) == '0')
            count = count - 1
        end do
    end subroutine significant

    function rounded(x, count) result(digits)
        real(real64), intent(in) :: x
        integer, intent(in) :: count
        character(len=count) :: digits
        character(len=40) :: text
        integer :: n
        write (text, '(es40.'//achar(48 + (count - 1)/10)//achar(48 + mod(count - 1, 10)) &
            //'e3)') abs(x)
        text = adjustl(text)
        n = index(text, 'E') - 1
        digits = text(1:1)//text(3:n)
    end function rounded

    subroutine test_decimals()
        !! Numbers of usual size with 0 to 20 decimals, and of any size with 0 to 25.
        integer :: k, decimals
        real(real64) :: x
        do k = 1, DRAWS
            x = real(draw(), real64)*2.0_real64**(-int(iand(draw(), 127_int64)))
            decimals = int(iand(shiftr(draw(), 9), 15_int64)) + int(iand(shiftr(draw(), 9), 4_int64))
            call one_fixed(x, decimals)
            call one_scientific(x, decimals)
            x = transfer(draw(), x)
            if (.not. abs(x) <= huge(x)) cycle
            call one_scientific(x, mod(k, 26))
            if (k <= DRAWS/100) call one_fixed(x, mod(k, 26))
        end do
        call test_assert(suite, .true., 'given decimals')
    end subroutine test_decimals

    subroutine test_exact_decimals()
        !! Exact middles, carries into a new digit, and numbers that vanish.
        integer :: k, decimals
        real(real64) :: x
        do k = 0, 4096
            do decimals = 0, 6
                call one_fixed(k/32.0_real64, decimals)
                call one_scientific(k/32.0_real64, decimals)
                call one_fixed(k*2.0_real64**60, decimals)
                call one_scientific(k*2.0_real64**60, decimals)
            end do
        end do
        do k = -20, 20
            do decimals = 0, 20
                x = 10.0_real64**k
                call one_fixed(x, decimals)
                call one_fixed(nearest(x, -1.0_real64), decimals)
                call one_fixed(-5*x, decimals)
                call one_scientific(nearest(x, -1.0_real64), decimals)
                call one_scientific(5*x, decimals)
            end do
        end do
        call one_fixed(huge(x), 2)
        call one_fixed(-tiny(x), 3)
        call one_scientific(transfer(1_int64, x), 30)
        call one_scientific(huge(x), 40)
        call test_assert(suite, .true., 'exact decimals')
    end subroutine test_exact_decimals

    subroutine one_fixed(x, decimals)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=400) :: text, reference
        character(len=10) :: form
        integer :: n
        write (form, '(a, i0, a)') '(f400.', decimals, ')'
        write (reference, form) x
        reference = adjustl(reference)
        ! the Fortran library ends without decimals in a point
        if (decimals == 0) reference = reference(1:len_trim(reference) - 1)
        call write_fixed(x, decimals, text, n)
        call check(text(1:n) == reference, 'fixed', text(1:n)//' for '//trim(reference))
    end subroutine one_fixed

    subroutine one_scientific(x, decimals)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=80) :: text, reference
        character(len=12) :: form
        integer :: n, e
        write (form, '(a, i0, a)') '(es80.', decimals, 'e3)'
        write (reference, form) x
        reference = adjustl(reference)
        ! as C: a small e, no point without decimals, a third digit only if needed
        e = index(reference, 'E')
        reference(e:e) = 'e'
        if (reference(e + 2:e + 2) == '0') reference(e + 2:) = reference(e + 3:)
        if (decimals == 0) reference(e - 1:) = reference(e:)
        call write_scientific(x, decimals, text, n)
        call check(text(1:n) == reference, 'scientific', text(1:n)//' for '//trim(reference))
    end subroutine one_scientific

    subroutine test_reading()
        !! 1 to 40 drawn digits with a point and an exponent, against the C library.
        character(len=80) :: text
        integer :: k, i, n, digits
        character(len=8) :: tail
        do k = 1, DRAWS
            digits = 1 + int(modulo(shiftr(draw(), 5), 40_int64))
            if (mod(k, 2) == 0) digits = 1 + mod(digits, 18)
            text = ' '
            do i = 1, digits
                text(i:i) = achar(48 + int(modulo(shiftr(draw(), 7), 10_int64)))
            end do
            n = int(modulo(shiftr(draw(), 7), int(digits + 1, int64)))
            text = text(1:n)//'.'//text(n + 1:)
            write (tail, '(a, i0)') 'e', modulo(shiftr(draw(), 7), 700_int64) - 360
            call one_reading(trim(text)//trim(tail))
            write (tail, '(a, i0)') 'E', modulo(shiftr(draw(), 7), 90_int64) - 50
            call one_reading(trim(text)//trim(tail))
        end do
        ! published hard cases, near the middle of two numbers or of the ends of the range
        call one_reading('2.2250738585072011e-308')
        call one_reading('2.2250738585072012e-308')
        call one_reading('6.631236846766477e-316')
        call one_reading('9007199254740993')
        call one_reading('9007199254740993.00000000000000000000000000000000001')
        call one_reading('8.98846567431158e307')
        call one_reading('1.7976931348623158e308')
        call one_reading('1.7976931348623159e308')
        call one_reading('2.4703282292062327e-324')
        call one_reading('2.4703282292062328e-324')
        call one_reading('7.0064923216240854e-46', 1)
        call one_reading('3.4028235677973366e38', -1)
        call one_reading('3.4028235677973365e38', -1)
        call one_reading('16777217')
        call one_reading('0.1e-400')
        call one_reading('0'//repeat('0', 400)//'1e-5')
        call one_reading('.'//repeat('0', 400)//'123e401')
        call one_reading('1'//repeat('0', 400)//'e-400')
        call test_assert(suite, .true., 'reading')
    end subroutine test_reading

    subroutine test_middles()
        !! All digits of the exact middle between two numbers, and one part in 10**770
        !! above and below it.
        integer :: k, n
        integer(int64) :: bits
        real(real64) :: x
        real(real32) :: s
        character(len=1200) :: text
        do k = 1, 3000
            ! the middle of two single precision numbers has a double of its own
            bits = modulo(draw(), 2139095039_int64)
            x = real(transfer(int(bits, int32), s), real64)
            x = (x + real(transfer(int(bits + 1, int32), s), real64))/2
            if (bits + 1 < 2139095040_int64) then
                call write_fixed(x, 150, text, n)
                call around(text(1:n))
            end if
            ! numbers with all digits lie next to their own middle after a 5 is added
            bits = modulo(draw(), 9218868437227405311_int64)
            call write_scientific(transfer(bits, x), 766, text, n)
            call one_reading(text(1:n))
        end do
        call around('9007199254740993')
        call around('4503599627370496.5')
        call around('4503599627370497.5')
        call test_assert(suite, .true., 'middles')
    end subroutine test_middles

    subroutine around(text)
        !! The middle in `text`, then the same followed by a one far away, then the
        !! digits below it.
        character(*), intent(in) :: text
        integer :: k
        character(len=len(text)) :: below
        call one_reading(text)
        if (index(text, '.') > 0) call one_reading(text//repeat('0', 900)//'1', 1)
        below = text
        do k = len(text), 1, -1
            if (scan(text(k:k), '123456789') > 0) exit
        end do
        if (k == 0) return
        below(k:k) = achar(iachar(text(k:k)) - 1)
        if (index(text, '.') > 0 .and. index(text, '.') < k) &
            call one_reading(below(1:k)//repeat('9', 900), -1)
    end subroutine around

    real(real32) function single_reference(text, side) result(s)
        !! From `strtod`, whose number may lie in the middle of two of single precision.
        !! Then `side` tells whether the text is below (-1) or above it (1).
        character(*), intent(in) :: text
        integer, intent(in), optional :: side
        real(real64) :: x
        real(real32) :: other
        x = strtod(text//c_null_char, c_null_ptr)
        s = real(x, real32)
        if (.not. present(side)) return
        other = nearest(s, real(side, real32))
        ! two of these numbers around x lie equally far from it, also at the end of the range
        if (side < 0 .and. real(s, real64) > x .and. s > huge(s)) s = huge(s)
        if (s > huge(s)) return
        if ((real(s, real64) - x)*side < 0 .and. &
            real(s, real64) - x == -(real(other, real64) - x)) s = other
    end function single_reference

    subroutine one_reading(text, side)
        character(*), intent(in) :: text
        integer, intent(in), optional :: side
        real(real64) :: x, reference
        real(real32) :: s, single
        logical :: ok
        call read_number(text, x, ok)
        reference = strtod(text//c_null_char, c_null_ptr)
        call check(transfer(x, 0_int64) == transfer(reference, 0_int64), 'read', text)
        call check(ok .eqv. reference <= huge(x), 'range', text)
        call read_number(text, s, ok)
        single = single_reference(text, side)
        call check(transfer(s, 0_int32) == transfer(single, 0_int32), 'read single', text)
        call check(ok .eqv. single <= huge(s), 'range of single', text)
    end subroutine one_reading

    subroutine test_refusals()
        character(len=8), parameter :: WRONG(16) = [character(len=8) :: '', ' ', '-', '.', '1e', &
            '1e+', 'e5', '1 2', '1..2', '1.2.3', '0x10', '1,5', '--1', 'infi', 'nano', '1.5f']
        real(real64) :: x
        integer(int64) :: i
        logical :: ok
        integer :: k
        do k = 1, size(WRONG)
            call read_number(trim(WRONG(k)), x, ok)
            call check(.not. ok, 'accepted as real', WRONG(k))
            call read_number(trim(WRONG(k)), i, ok)
            call check(.not. ok, 'accepted as integer', WRONG(k))
        end do
        call read_number('9223372036854775808', i, ok)
        call test_assert(suite, .not. ok, 'integer too large')
        call read_number('-9223372036854775809', i, ok)
        call test_assert(suite, .not. ok, 'integer too small')
        call read_number('92233720368547758070', i, ok)
        call test_assert(suite, .not. ok, 'integer with one digit too many')
        call read_number('1.0', i, ok)
        call test_assert(suite, .not. ok, 'real as integer')
        call read_number('  +1.5D+01 ', x, ok)
        call test_assert(suite, ok .and. x == 15, 'blanks, signs and D')
        call read_number('5.', x, ok)
        call test_assert(suite, ok .and. x == 5, 'nothing after the point')
        call read_number('-.5', x, ok)
        call test_assert(suite, ok .and. x == -0.5_real64, 'nothing before the point')
        call read_number('-inf', x, ok)
        call test_assert(suite, ok .and. x < -huge(x), 'infinity')
        call read_number('NaN', x, ok)
        call test_assert(suite, ok .and. iand(transfer(x, i), not(ishft(1_int64, 63))) == &
            9221120237041090560_int64, 'not a number')
    end subroutine test_refusals

end program test_number
