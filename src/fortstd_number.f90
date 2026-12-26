module fortstd_number
    !! Numbers to text and text to numbers, correctly rounded, without the input
    !! and output of the Fortran run-time library.
    !!
    !! `write_number` gives the fewest digits that read back as the same number,
    !! `write_fixed` and `write_scientific` a given number of decimals as C's
    !! `%.nf` and `%.ne` do. All fill `text(1:n)`, and `n = 0` says that `text` is
    !! too short. 24 characters suffice for every result of `write_number`.
    !! The module uses neither input and output nor allocation nor another module
    !! apart from its table, so a run-time library can contain it.
    !!
    !! Shortest digits: R. Giulietti, The Schubfach way to render doubles, 2020.
    !! Reading: D. Lemire, Number parsing at a gigabyte per second, 2021, with the
    !! proof of N. Mushtak and D. Lemire, 2023, that numbers of up to 19 digits
    !! need no second way. Longer ones and undecided roundings compare exact digits.
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    use fortstd_powers_of_ten, only: POWER_FIRST, POWER_LAST, POWER_HIGH, POWER_LOW
    implicit none
    private

    public :: write_number, write_fixed, write_scientific, read_number

    interface write_number
        module procedure write_int32, write_int64, write_real32, write_real64
    end interface write_number

    interface write_fixed
        module procedure write_fixed_real32, write_fixed_real64
    end interface write_fixed

    interface write_scientific
        module procedure write_scientific_real32, write_scientific_real64
    end interface write_scientific

    interface read_number
        !! `ok` is false if `text`, apart from blanks around it, is not a number or
        !! beyond the range of the type. A real then is an infinity in the second case.
        module procedure read_int32, read_int64, read_real32, read_real64
    end interface read_number

    !> A binary format: bits of the fraction and largest biased exponent.
    type :: format_t
        integer :: fraction, exponent_max
    end type format_t
    type(format_t), parameter :: SINGLE = format_t(23, 255), DOUBLE = format_t(52, 2047)

    integer(int64), parameter :: SIGN_BIT = ishft(1_int64, 63)
    !> Ten times a smaller integer has no place in this kind.
    integer(int64), parameter :: SMALLEST_TENTH = -922337203685477580_int64
    integer(int64), parameter :: LOW_HALF = int(z'FFFFFFFF', int64)
    integer(int64), parameter :: TEN(0:18) = [1_int64, 10_int64, 100_int64, 1000_int64, &
        10000_int64, 100000_int64, 1000000_int64, 10000000_int64, 100000000_int64, &
        1000000000_int64, 10000000000_int64, 100000000000_int64, 1000000000000_int64, &
        10000000000000_int64, 100000000000000_int64, 1000000000000000_int64, &
        10000000000000000_int64, 100000000000000000_int64, 1000000000000000000_int64]

    !> Digits that decide between two neighbouring numbers: the exact middle of
    !> two of them has at most 768.
    integer, parameter :: MAX_DIGITS = 800
    integer, parameter :: LIMBS = 125
    integer(int64), parameter :: LIMB = 1000000000_int64

    character(*), parameter :: PAIRS = &
        '0001020304050607080910111213141516171819202122232425262728293031323334' // &
        '3536373839404142434445464748495051525354555657585960616263646566676869' // &
        '707172737475767778798081828384858687888990919293949596979899'

contains

    pure subroutine write_int32(x, text, n)
        integer(int32), intent(in) :: x
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        call write_int64(int(x, int64), text, n)
    end subroutine write_int32

    pure subroutine write_int64(x, text, n)
        integer(int64), intent(in) :: x
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        integer(int64) :: v
        integer :: sign
        n = 0
        if (x == -huge(x) - 1) then
            ! its absolute value is no integer of this kind
            if (len(text) < 20) return
            text(1:20) = '-9223372036854775808'
            n = 20
            return
        end if
        v = abs(x)
        sign = merge(1, 0, x < 0)
        n = sign + digit_count(v)
        if (n > len(text)) then
            n = 0
            return
        end if
        if (sign == 1) text(1:1) = '-'
        call put_digits(v, text(sign + 1:n))
    end subroutine write_int64

    pure subroutine write_real32(x, text, n)
        real(real32), intent(in) :: x
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        integer(int64) :: bits
        bits = int(transfer(x, 0_int32), int64)
        call write_shortest(iand(bits, int(z'7FFFFFFF', int64)), bits < 0, SINGLE, text, n)
    end subroutine write_real32

    pure subroutine write_real64(x, text, n)
        real(real64), intent(in) :: x
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        integer(int64) :: bits
        bits = transfer(x, 0_int64)
        call write_shortest(iand(bits, not(SIGN_BIT)), bits < 0, DOUBLE, text, n)
    end subroutine write_real64

    !> Plain digits for magnitudes from 1e-5 to below 1e16, always with a decimal
    !> point, otherwise an exponent: 0.1, 100.0, 1.5e-7, 1e300.
    pure subroutine write_shortest(bits, negative, form, text, n)
        integer(int64), intent(in) :: bits
        logical, intent(in) :: negative
        type(format_t), intent(in) :: form
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        character(len=24) :: buf
        integer(int64) :: d, m
        integer :: e, k, digits, point, p
        p = 0
        if (negative) then
            buf(1:1) = '-'
            p = 1
        end if
        if (bits >= ishft(int(form%exponent_max, int64), form%fraction)) then
            call put_special(bits, form, buf, p)
        else if (bits == 0) then
            buf(p + 1:p + 3) = '0.0'
            p = p + 3
        else
            call split(bits, form, m, e)
            call shortest_digits(m, e, iand(bits, ishft(1_int64, form%fraction) - 1) == 0 &
                .and. shiftr(bits, form%fraction) > 1, d, k)
            do while (mod(d, 10_int64) == 0)
                d = d/10
                k = k + 1
            end do
            digits = digit_count(d)
            ! the decimal point stands after this many digits
            point = digits + k
            if (point > 16 .or. point < -4) then
                call put_digits(d, buf(p + 2:p + 1 + digits))
                buf(p + 1:p + 1) = buf(p + 2:p + 2)
                p = p + 1
                if (digits > 1) then
                    buf(p + 1:p + 1) = '.'
                    p = p + digits
                end if
                buf(p + 1:p + 1) = 'e'
                p = p + 1
                if (point < 1) then
                    buf(p + 1:p + 1) = '-'
                    p = p + 1
                end if
                e = digit_count(int(abs(point - 1), int64))
                call put_digits(int(abs(point - 1), int64), buf(p + 1:p + e))
                p = p + e
            else if (point <= 0) then
                buf(p + 1:p + 2) = '0.'
                buf(p + 3:p + 2 - point) = '0000'
                p = p + 2 - point
                call put_digits(d, buf(p + 1:p + digits))
                p = p + digits
            else if (point < digits) then
                call put_digits(d/TEN(digits - point), buf(p + 1:p + point))
                buf(p + point + 1:p + point + 1) = '.'
                call put_digits(mod(d, TEN(digits - point)), buf(p + point + 2:p + digits + 1))
                p = p + digits + 1
            else
                call put_digits(d*TEN(point - digits), buf(p + 1:p + point))
                buf(p + point + 1:p + point + 2) = '.0'
                p = p + point + 2
            end if
        end if
        n = 0
        if (p > len(text)) return
        text(1:p) = buf(1:p)
        n = p
    end subroutine write_shortest

    !> The fewest digits d with d 10**k inside the rounding interval of m 2**e and
    !> the closest of these. The interval below a power of two is half as wide.
    pure subroutine shortest_digits(m, e, narrow, d, k)
        integer(int64), intent(in) :: m
        integer, intent(in) :: e
        logical, intent(in) :: narrow
        integer(int64), intent(out) :: d
        integer, intent(out) :: k
        integer(int64) :: s, t, below, middle, above
        integer :: h, odd
        logical :: down, up
        odd = int(iand(m, 1_int64))
        k = shift_down(e*1262611 - merge(524031, 0, narrow), 22)
        h = e + power_bits(-k) + 1
        below = scaled(-k, shiftl(4*m - merge(1, 2, narrow), h)) + odd
        middle = scaled(-k, shiftl(4*m, h))
        above = scaled(-k, shiftl(4*m + 2, h)) - odd
        s = middle/4
        if (s >= 10) then
            t = s/10
            down = below <= 40*t
            up = 40*t + 40 <= above
            if (down .neqv. up) then
                d = t + merge(1, 0, up)
                k = k + 1
                return
            end if
        end if
        down = below <= 4*s
        up = 4*s + 4 <= above
        if (down .neqv. up) then
            d = s + merge(1, 0, up)
        else if (middle == 4*s + 2) then
            d = s + iand(s, 1_int64)
        else
            d = s + merge(1, 0, middle > 4*s + 2)
        end if
    end subroutine shortest_digits

    !> The integer part of the power times c / 2**127, odd if anything was cut off.
    pure integer(int64) function scaled(power, c) result(r)
        integer, intent(in) :: power
        integer(int64), intent(in) :: c
        integer(int64) :: high, low, high_low, low_low
        call multiply(POWER_HIGH(power), c, high, low)
        call multiply(POWER_LOW(power), c, high_low, low_low)
        low = low + high_low
        if (less(low, high_low)) high = high + 1
        r = ior(high, merge(1_int64, 0_int64, less(1_int64, low)))
    end function scaled

    pure subroutine write_fixed_real32(x, decimals, text, n)
        real(real32), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        call write_fixed_real64(real(x, real64), decimals, text, n)
    end subroutine write_fixed_real32

    pure subroutine write_fixed_real64(x, decimals, text, n)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        character(len=1200) :: digits
        integer(int64) :: bits, d, m
        integer :: e, places, count, point, first
        logical :: done
        n = 0
        call start_real(x, bits, text, first, done)
        if (done) then
            n = max(first, 0)
            return
        end if
        places = max(decimals, 0)
        call split(bits, DOUBLE, m, e)
        call decimal_integer(m, e, places, d, done)
        if (done) then
            count = max(digit_count(d), places + 1)
            if (count > len(digits)) return
            call put_digits(d, digits(1:count))
            point = count - places
        else
            call exact_digits(m, e, digits, count, point)
            call round_digits(digits, count, point, point + places)
            if (point <= 0) then
                ! no digit before the decimal point: write the zeros
                if (count + 1 - point > len(digits)) return
                digits(1:count + 1 - point) = repeat('0', 1 - point)//digits(1:count)
                count = count + 1 - point
                point = 1
            end if
        end if
        if (first + point + merge(places + 1, 0, places > 0) > len(text)) return
        text(first + 1:first + point) = digits(1:point)
        n = first + point
        if (places == 0) return
        text(n + 1:n + 1) = '.'
        text(n + 2:n + 1 + places) = repeat('0', places)
        count = min(count - point, places)
        text(n + 2:n + 1 + count) = digits(point + 1:point + count)
        n = n + 1 + places
    end subroutine write_fixed_real64

    pure subroutine write_scientific_real32(x, decimals, text, n)
        real(real32), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        call write_scientific_real64(real(x, real64), decimals, text, n)
    end subroutine write_scientific_real32

    pure subroutine write_scientific_real64(x, decimals, text, n)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=*), intent(inout) :: text
        integer, intent(out) :: n
        character(len=1200) :: digits
        integer(int64) :: bits, d, m
        integer :: e, places, count, point, first, width
        logical :: done
        n = 0
        call start_real(x, bits, text, first, done)
        if (done) then
            n = max(first, 0)
            return
        end if
        places = max(decimals, 0)
        call split(bits, DOUBLE, m, e)
        done = .false.
        if (m == 0) then
            count = 1
            digits(1:1) = '0'
            point = 1
            done = .true.
        else if (places <= 16) then
            ! from the binary exponent, right or one too small
            point = shift_down((e + 63 - int(leadz(m)))*315653, 20) + 1
            call decimal_integer(m, e, places + 1 - point, d, done)
            if (done) then
                if (d >= TEN(places + 1)) then
                    point = point + 1
                    call decimal_integer(m, e, places + 1 - point, d, done)
                end if
            end if
            count = places + 1
            if (done) call put_digits(d, digits(1:count))
        end if
        if (.not. done) then
            call exact_digits(m, e, digits, count, point)
            call round_digits(digits, count, point, places + 1)
        end if
        e = merge(0, point - 1, m == 0)
        width = merge(3, 2, abs(e) >= 100)
        if (first + 3 + width + merge(places + 1, 0, places > 0) > len(text)) return
        text(first + 1:first + 1) = digits(1:1)
        n = first + 1
        if (places > 0) then
            text(n + 1:n + 1) = '.'
            text(n + 2:n + 1 + places) = repeat('0', places)
            count = min(count - 1, places)
            text(n + 2:n + 1 + count) = digits(2:1 + count)
            n = n + 1 + places
        end if
        text(n + 1:n + 2) = merge('e-', 'e+', e < 0)
        call put_digits(int(abs(e), int64), text(n + 3:n + 2 + width))
        n = n + 2 + width
    end subroutine write_scientific_real64

    !> Sign and what is no finite number. `first` is the length of `text` so far, or
    !> -1 if it does not fit.
    pure subroutine start_real(x, bits, text, first, done)
        real(real64), intent(in) :: x
        integer(int64), intent(out) :: bits
        character(len=*), intent(inout) :: text
        integer, intent(out) :: first
        logical, intent(out) :: done
        character(len=9) :: buf
        first = 0
        bits = transfer(x, 0_int64)
        if (bits < 0) then
            bits = iand(bits, not(SIGN_BIT))
            first = 1
            buf(1:1) = '-'
        end if
        done = bits >= ishft(int(DOUBLE%exponent_max, int64), DOUBLE%fraction)
        if (done) call put_special(bits, DOUBLE, buf, first)
        if (first > len(text)) then
            first = -1
            done = .true.
            return
        end if
        text(1:first) = buf(1:first)
    end subroutine start_real

    !> After a possible sign at `buf(1:p)`. What is not a number has no sign.
    pure subroutine put_special(bits, form, buf, p)
        integer(int64), intent(in) :: bits
        type(format_t), intent(in) :: form
        character(len=*), intent(inout) :: buf
        integer, intent(inout) :: p
        if (bits == ishft(int(form%exponent_max, int64), form%fraction)) then
            buf(p + 1:p + 8) = 'Infinity'
            p = p + 8
        else
            buf(1:3) = 'NaN'
            p = 3
        end if
    end subroutine put_special

    !> d = m 2**e 10**power rounded to an integer, half to even. `done` is false if
    !> d has more than 62 bits or 192 bits of the product do not decide the rounding.
    pure subroutine decimal_integer(m, e, power, d, done)
        integer(int64), intent(in) :: m
        integer, intent(in) :: e, power
        integer(int64), intent(out) :: d
        logical, intent(out) :: done
        integer(int64) :: high, middle, low, carry, rest, half
        integer :: shift, cut
        d = 0
        done = m == 0
        if (done) return
        if (power < POWER_FIRST .or. power > POWER_LAST) return
        shift = leadz(m) - 1
        cut = shift - 1 - e - power_bits(power)
        if (cut < 1) return
        if (cut > 63) then
            ! below a half
            done = .true.
            return
        end if
        call multiply(POWER_HIGH(power), shiftl(m, shift), high, middle)
        call multiply(POWER_LOW(power), shiftl(m, shift), carry, low)
        middle = middle + carry
        if (less(middle, carry)) high = high + 1
        d = shiftr(high, cut)
        half = shiftl(1_int64, cut - 1)
        rest = iand(high, shiftl(half, 1) - 1)
        done = .true.
        if (rest > half) then
            d = d + 1
        else if (rest == half) then
            if (power >= 0 .and. power <= 55) then
                ! the power is exact
                if (middle == 0 .and. low == 0) then
                    d = d + iand(d, 1_int64)
                else
                    d = d + 1
                end if
            else if (less(1_int64, middle)) then
                d = d + 1
            else
                done = .false.
            end if
        end if
    end subroutine decimal_integer

    !> All digits of m 2**e, the decimal point after the first `point` of them.
    pure subroutine exact_digits(m, e, digits, count, point)
        integer(int64), intent(in) :: m
        integer, intent(in) :: e
        character(len=*), intent(inout) :: digits
        integer, intent(out) :: count, point
        integer(int64) :: x(LIMBS), carry, factor
        integer :: n, left, step, i, zeros
        x(1) = mod(m, LIMB)
        x(2) = m/LIMB
        n = merge(2, 1, x(2) > 0)
        left = abs(e)
        do while (left > 0)
            ! 2**e for e > 0, otherwise 5**(-e) with the point moved by -e
            if (e > 0) then
                step = min(left, 32)
                factor = shiftl(1_int64, step)
            else
                step = min(left, 13)
                factor = 5_int64**step
            end if
            left = left - step
            carry = 0
            do i = 1, n
                carry = carry + x(i)*factor
                x(i) = mod(carry, LIMB)
                carry = carry/LIMB
            end do
            do while (carry > 0)
                n = n + 1
                x(n) = mod(carry, LIMB)
                carry = carry/LIMB
            end do
        end do
        do i = 1, n
            call put_digits(x(n + 1 - i), digits(9*i - 8:9*i))
        end do
        zeros = 9 - digit_count(x(n))
        count = 9*n - zeros
        digits(1:count) = digits(zeros + 1:9*n)
        point = count + min(e, 0)
    end subroutine exact_digits

    !> Keeps the first `keep` digits, rounded half to even. A new first digit moves
    !> the point.
    pure subroutine round_digits(digits, count, point, keep)
        character(len=*), intent(inout) :: digits
        integer, intent(inout) :: count, point
        integer, intent(in) :: keep
        logical :: up
        integer :: i
        if (keep >= count) return
        if (keep < 0) then
            count = 0
            point = 1
            digits(1:1) = '0'
            count = 1
            return
        end if
        up = digits(keep + 1:keep + 1) > '5'
        if (digits(keep + 1:keep + 1) == '5') then
            up = verify(digits(keep + 2:count), '0') > 0
            if (.not. up .and. keep > 0) up = scan(digits(keep:keep), '13579') > 0
        end if
        count = keep
        if (up) then
            do i = keep, 1, -1
                if (digits(i:i) /= '9') then
                    digits(i:i) = achar(iachar(digits(i:i)) + 1)
                    return
                end if
                digits(i:i) = '0'
            end do
            digits(2:count + 1) = digits(1:count)
            digits(1:1) = '1'
            count = count + 1
            point = point + 1
        else if (keep == 0) then
            digits(1:1) = '0'
            count = 1
            point = 1
        end if
    end subroutine round_digits

    pure subroutine read_int32(text, x, ok)
        character(len=*), intent(in) :: text
        integer(int32), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: v
        call read_int64(text, v, ok)
        ok = ok .and. v >= -int(huge(x), int64) - 1 .and. v <= int(huge(x), int64)
        x = 0
        if (ok) x = int(v, int32)
    end subroutine read_int32

    pure subroutine read_int64(text, x, ok)
        character(len=*), intent(in) :: text
        integer(int64), intent(out) :: x
        logical, intent(out) :: ok
        integer :: i, last, digit
        integer(int64) :: v
        logical :: negative
        x = 0
        ok = .false.
        call trim_blanks(text, i, last)
        if (i > last) return
        negative = text(i:i) == '-'
        if (negative .or. text(i:i) == '+') i = i + 1
        if (i > last) return
        ! downwards from zero, since the smallest integer has no positive partner
        v = 0
        do i = i, last
            digit = iachar(text(i:i)) - 48
            if (digit < 0 .or. digit > 9) return
            if (v < SMALLEST_TENTH) return
            v = 10*v
            if (v < -huge(v) - 1 + digit) return
            v = v - digit
        end do
        if (.not. negative) then
            if (v < -huge(v)) return
            v = -v
        end if
        x = v
        ok = .true.
    end subroutine read_int64

    pure subroutine read_real32(text, x, ok)
        character(len=*), intent(in) :: text
        real(real32), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: bits
        logical :: negative
        call read_bits(text, SINGLE, bits, negative, ok)
        x = transfer(int(bits, int32), x)
        if (negative) x = -x
    end subroutine read_real32

    pure subroutine read_real64(text, x, ok)
        character(len=*), intent(in) :: text
        real(real64), intent(out) :: x
        logical, intent(out) :: ok
        integer(int64) :: bits
        logical :: negative
        call read_bits(text, DOUBLE, bits, negative, ok)
        x = transfer(bits, x)
        if (negative) x = -x
    end subroutine read_real64

    pure subroutine read_bits(text, form, bits, negative, ok)
        character(len=*), intent(in) :: text
        type(format_t), intent(in) :: form
        integer(int64), intent(out) :: bits
        logical, intent(out) :: negative, ok
        integer(int64) :: w, exponent, infinite, next
        integer :: i, last, digit, count, kept, start, stop, dot
        logical :: seen, point, minus
        bits = 0
        ok = .false.
        negative = .false.
        infinite = ishft(int(form%exponent_max, int64), form%fraction)
        call trim_blanks(text, i, last)
        if (i > last) return
        negative = text(i:i) == '-'
        if (negative .or. text(i:i) == '+') i = i + 1
        ! value = w 10**exponent from the first 18 digits, `count` in all
        start = i
        w = 0
        dot = 0
        do i = start, min(last, start + 17)
            ! so few characters need no count
            digit = iachar(text(i:i)) - 48
            if (digit >= 0 .and. digit <= 9) then
                w = 10*w + digit
            else if (text(i:i) == '.' .and. dot == 0) then
                dot = i
            else
                exit
            end if
        end do
        point = dot > 0
        seen = i > start + merge(1, 0, point)
        exponent = 0
        if (point) exponent = dot + 1 - i
        count = 0
        if (w > 0) count = digit_count(w)
        kept = count
        do i = i, last
            digit = iachar(text(i:i)) - 48
            if (digit >= 0 .and. digit <= 9) then
                if (count > 0 .or. digit > 0) count = count + 1
                if (count <= 18) then
                    w = 10*w + digit
                    kept = count
                    if (point) exponent = exponent - 1
                else if (.not. point) then
                    exponent = exponent + 1
                end if
            else if (text(i:i) == '.' .and. .not. point) then
                point = .true.
            else
                exit
            end if
        end do
        if (.not. seen) then
            if (.not. point) call read_special(text(start:last), form, bits, ok)
            return
        end if
        stop = i - 1
        if (i <= last) then
            if (scan(text(i:i), 'eEdD') == 0) return
            i = i + 1
            if (i > last) return
            minus = text(i:i) == '-'
            if (minus .or. text(i:i) == '+') i = i + 1
            if (i > last) return
            next = 0
            do i = i, last
                digit = iachar(text(i:i)) - 48
                if (digit < 0 .or. digit > 9) return
                ! no text is long enough to bring back an exponent of this size
                if (next < 100000000000_int64) next = 10*next + digit
            end do
            exponent = exponent + merge(-next, next, minus)
        end if
        ok = .true.
        if (w == 0) return
        bits = nearest_bits(w, exponent, form)
        if (count > kept) then
            if (nearest_bits(w + 1, exponent, form) /= bits) &
                call decide(text(start:stop), exponent, form, bits)
        end if
        ok = bits < infinite
    end subroutine read_bits

    pure subroutine read_special(text, form, bits, ok)
        character(len=*), intent(in) :: text
        type(format_t), intent(in) :: form
        integer(int64), intent(out) :: bits
        logical, intent(out) :: ok
        character(len=8) :: word
        integer :: i, c
        bits = 0
        ok = .false.
        if (len(text) > 8) return
        word = ' '
        do i = 1, len(text)
            c = iachar(text(i:i))
            if (c >= 65 .and. c <= 90) c = c + 32
            word(i:i) = achar(c)
        end do
        ok = word == 'inf' .or. word == 'infinity' .or. word == 'nan'
        if (.not. ok) return
        bits = ishft(int(form%exponent_max, int64), form%fraction)
        if (word == 'nan') bits = bits + ishft(1_int64, form%fraction - 1)
    end subroutine read_special

    !> The bits of the number of this format nearest to w 10**q, 0 < w < 10**18 + 1.
    pure integer(int64) function nearest_bits(w, q, form) result(bits)
        integer(int64), intent(in) :: w, q
        type(format_t), intent(in) :: form
        integer(int64) :: high, low, second, unused, mask, m
        integer :: power, zeros, upper, shift, e
        bits = 0
        if (q < POWER_FIRST) return
        bits = ishft(int(form%exponent_max, int64), form%fraction)
        if (q > 308) return
        power = int(q)
        zeros = leadz(w)
        call multiply(POWER_HIGH(power), shiftl(w, zeros), high, low)
        mask = shiftr(-1_int64, form%fraction + 3)
        if (iand(high, mask) == mask) then
            ! above 10**55 the table is rounded up and the proof asks for down
            call multiply(POWER_LOW(power) - merge(1, 0, power > 55), shiftl(w, zeros), &
                second, unused)
            low = low + second
            if (less(low, second)) high = high + 1
        end if
        upper = int(shiftr(high, 63))
        shift = upper + 61 - form%fraction
        m = shiftr(high, shift)
        e = power_bits(power) + 63 + upper - zeros + form%exponent_max/2
        if (e <= 0) then
            bits = 0
            if (1 - e >= 64) return
            m = shiftr(m, 1 - e)
            bits = shiftr(m + iand(m, 1_int64), 1)
            return
        end if
        if (e >= form%exponent_max) return
        if (.not. less(1_int64, low) .and. iand(m, 3_int64) == 1) then
            ! exactly between two numbers, possible for these powers only
            if (power >= merge(-4, -17, form%fraction == 52) .and. &
                power <= merge(23, 10, form%fraction == 52)) then
                if (shiftl(m, shift) == high) m = m - 1
            end if
        end if
        m = shiftr(m + iand(m, 1_int64), 1)
        ! a carry out of the fraction raises the exponent
        bits = shiftl(int(e - 1, int64), form%fraction) + m
    end function nearest_bits

    !> Corrects `bits` for the digits in `text` by exact comparison with the middle
    !> to its neighbours. `exponent` belongs to the first 18 digits.
    pure subroutine decide(text, exponent, form, bits)
        character(len=*), intent(in) :: text
        integer(int64), intent(in) :: exponent
        type(format_t), intent(in) :: form
        integer(int64), intent(inout) :: bits
        character(len=MAX_DIGITS) :: digits
        integer(int64) :: infinite
        integer :: i, count, order
        integer(int64) :: point
        infinite = ishft(int(form%exponent_max, int64), form%fraction)
        count = 0
        do i = 1, len(text)
            if (text(i:i) == '.') cycle
            if (count == 0 .and. text(i:i) == '0') cycle
            if (count == MAX_DIGITS) then
                ! only whether something follows matters
                if (text(i:i) /= '0') digits(count:count) = '1'
                cycle
            end if
            count = count + 1
            digits(count:count) = text(i:i)
        end do
        point = exponent + 18
        bits = min(bits, infinite - 1)
        do while (bits > 0)
            order = compare_middle(digits(1:count), point, bits - 1, form)
            if (order > 0 .or. (order == 0 .and. iand(bits, 1_int64) == 0)) exit
            bits = bits - 1
        end do
        do while (bits < infinite)
            order = compare_middle(digits(1:count), point, bits, form)
            if (order < 0 .or. (order == 0 .and. iand(bits, 1_int64) == 0)) exit
            bits = bits + 1
        end do
    end subroutine decide

    !> Sign of the difference between the number with these digits, its decimal point
    !> after the first `point` of them, and the middle above `lower`.
    pure integer function compare_middle(digits, point, lower, form) result(order)
        character(len=*), intent(in) :: digits
        integer(int64), intent(in) :: point, lower
        type(format_t), intent(in) :: form
        character(len=1200) :: middle
        integer(int64) :: m
        integer :: e, n, middle_point, k
        call split(lower, form, m, e)
        call exact_digits(2*m + 1, e - 1, middle, n, middle_point)
        order = 0
        if (point /= middle_point) then
            order = merge(1, -1, point > middle_point)
            return
        end if
        k = min(n, len(digits))
        if (digits(1:k) /= middle(1:k)) then
            order = merge(1, -1, digits(1:k) > middle(1:k))
        else if (len(digits) > k) then
            order = merge(1, 0, verify(digits(k + 1:), '0') > 0)
        else if (n > k) then
            order = merge(-1, 0, verify(middle(k + 1:n), '0') > 0)
        end if
    end function compare_middle

    !> The finite number with these bits is m 2**e.
    pure subroutine split(bits, form, m, e)
        integer(int64), intent(in) :: bits
        type(format_t), intent(in) :: form
        integer(int64), intent(out) :: m
        integer, intent(out) :: e
        e = int(shiftr(bits, form%fraction))
        m = iand(bits, shiftl(1_int64, form%fraction) - 1)
        if (e > 0) then
            m = m + shiftl(1_int64, form%fraction)
        else
            e = 1
        end if
        e = e - form%exponent_max/2 - form%fraction
    end subroutine split

    !> The binary exponent of 10**power: floor(power log2(10)).
    pure integer function power_bits(power)
        integer, intent(in) :: power
        power_bits = shift_down(power*1741647, 19)
    end function power_bits

    !> i 2**(-places), rounded down: shifta, which nvfortran does not have.
    pure integer function shift_down(i, places)
        integer, intent(in) :: i, places
        shift_down = merge(not(shiftr(not(i), places)), shiftr(i, places), i < 0)
    end function shift_down

    !> The 128 bits of a b, both without sign.
    pure subroutine multiply(a, b, high, low)
        integer(int64), intent(in) :: a, b
        integer(int64), intent(out) :: high, low
        integer(int64) :: ah, al, bh, bl, cross, mid
        ah = shiftr(a, 32)
        al = iand(a, LOW_HALF)
        bh = shiftr(b, 32)
        bl = iand(b, LOW_HALF)
        low = al*bl
        cross = ah*bl + shiftr(low, 32)
        mid = al*bh + iand(cross, LOW_HALF)
        high = ah*bh + shiftr(cross, 32) + shiftr(mid, 32)
        low = ior(shiftl(mid, 32), iand(low, LOW_HALF))
    end subroutine multiply

    !> a < b for integers without sign.
    pure logical function less(a, b)
        integer(int64), intent(in) :: a, b
        less = ieor(a, SIGN_BIT) < ieor(b, SIGN_BIT)
    end function less

    !> Digits of v >= 0.
    pure integer function digit_count(v) result(n)
        integer(int64), intent(in) :: v
        n = shiftr((64 - leadz(ior(v, 1_int64)))*1233, 12)
        if (n > 18) then
            n = 19
        else if (v >= TEN(n)) then
            n = n + 1
        end if
        n = max(n, 1)
    end function digit_count

    !> v >= 0 right-aligned in `text`, with zeros in front.
    pure subroutine put_digits(v, text)
        integer(int64), intent(in) :: v
        character(len=*), intent(inout) :: text
        integer(int64) :: rest, next
        integer(int32) :: part, upper
        integer :: i, first
        rest = v
        i = len(text)
        do while (i > 0)
            ! nine digits at a time, since short integers divide faster
            next = rest/LIMB
            part = int(rest - LIMB*next, int32)
            rest = next
            first = max(i - 8, 1)
            do while (i > first)
                upper = part/100
                part = 2*(part - 100*upper)
                text(i - 1:i) = PAIRS(part + 1:part + 2)
                part = upper
                i = i - 2
            end do
            if (i == first) then
                text(i:i) = achar(48 + mod(part, 10))
                i = i - 1
            end if
        end do
    end subroutine put_digits

    !> The first and last character that is no blank.
    pure subroutine trim_blanks(text, first, last)
        character(len=*), intent(in) :: text
        integer, intent(out) :: first, last
        last = len_trim(text)
        do first = 1, last
            if (text(first:first) /= ' ') exit
        end do
    end subroutine trim_blanks

end module fortstd_number
