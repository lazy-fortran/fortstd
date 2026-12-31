module fortstd_string
    !! Strings of any length, lists of them, and a builder whose buffer grows
    !! geometrically, so building a string from pieces costs time linear in its
    !! length.
    !!
    !! A `string_t` and text mix freely: `s = 'a'`, `s = s//'b'`, `s == 'ab'`, `print *, s`.
    !! `//` also takes numbers and logical values: `'x = '//x`. Comparisons are by the
    !! bytes, and a blank at the end counts, unlike that between two texts.
    use iso_fortran_env, only: int32, int64, real32, real64
    use fortstd_number, only: write_fixed, write_number
    implicit none
    private

    type, public :: string_t
        !! Work in threads has no variables of this type but lists or arrays in a type of its own: gfortran before 16 keeps
        !! variables of a type with its own `write` in one place for all threads.
        character(len=:), allocatable :: s
    contains
        procedure, private :: write_string
        generic :: write(formatted) => write_string
    end type string_t

    type, public :: string_list_t
        type(string_t), allocatable :: items(:)
        integer :: n = 0
    contains
        procedure :: push => list_push
        procedure :: get => list_get
        procedure :: sort => list_sort
        procedure :: join => list_join
        procedure :: has => list_has
    end type string_list_t

    type, public :: builder_t
        character(len=:), allocatable :: buf
        integer :: n = 0
    contains
        procedure :: add => builder_add
        procedure :: add_int => builder_add_int
        procedure :: add_real => builder_add_real
        procedure :: str => builder_str
        procedure :: clear => builder_clear
    end type builder_t

    public :: str, to_lower, to_upper, starts_with, ends_with, replace_all, contains_str, find_str, &
        strip, repeat_str, split, len, assignment(=), operator(//), operator(==), operator(/=), &
        operator(<), operator(<=), operator(>), operator(>=)

    ! The result of a function has a declared length here, never len=:. gfortran keeps such a length in a static variable of the
    ! caller, which all its threads share, also with -frecursive
    interface number_length
        module procedure length_int32, length_int64, length_real32, length_real64, length_logical
    end interface number_length

    interface fixed_length
        module procedure length_fixed32, length_fixed64
    end interface fixed_length

    interface str
        !! As text: an integer, a real with the fewest digits that give it back or with
        !! `decimals` of them, `true` or `false`, a string.
        module procedure str_int32, str_int64, str_real32, str_real64, str_decimals32, str_decimals64, &
            str_logical, str_string
    end interface str

    interface len
        module procedure length
    end interface len

    interface assignment(=)
        module procedure text_to_string, string_to_text
    end interface assignment(=)

    interface operator(//)
        module procedure string_string, string_text, text_string
        module procedure text_int32, text_int64, text_real32, text_real64, text_logical
        module procedure int32_text, int64_text, real32_text, real64_text, logical_text
    end interface operator(//)

    interface operator(==)
        module procedure equal_strings, equal_string_text, equal_text_string
    end interface operator(==)

    interface operator(/=)
        module procedure different_strings, different_string_text, different_text_string
    end interface operator(/=)

    interface operator(<)
        module procedure string_before
    end interface operator(<)

    interface operator(<=)
        module procedure string_not_behind
    end interface operator(<=)

    interface operator(>)
        module procedure string_behind
    end interface operator(>)

    interface operator(>=)
        module procedure string_not_before
    end interface operator(>=)

contains

    ! ------ string_t. A string without a value is empty

    pure integer function length(a)
        type(string_t), intent(in) :: a
        length = 0
        if (allocated(a%s)) length = len(a%s)
    end function length

    pure function str_string(a) result(s)
        type(string_t), intent(in) :: a
        character(len=length(a)) :: s
        if (allocated(a%s)) s = a%s
    end function str_string

    pure subroutine text_to_string(a, b)
        type(string_t), intent(out) :: a
        character(*), intent(in) :: b
        a%s = b
    end subroutine text_to_string

    pure subroutine string_to_text(a, b)
        character(len=:), allocatable, intent(out) :: a
        type(string_t), intent(in) :: b
        a = str(b)
    end subroutine string_to_text

    subroutine write_string(self, unit, iotype, v_list, iostat, iomsg)
        class(string_t), intent(in) :: self
        integer, intent(in) :: unit, v_list(:)
        character(*), intent(in) :: iotype
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        iostat = 0
        if (allocated(self%s)) write (unit, '(a)', iostat=iostat, iomsg=iomsg) self%s
    end subroutine write_string

    pure function string_string(a, b) result(s)
        type(string_t), intent(in) :: a, b
        character(len=len(a) + len(b)) :: s
        s = str(a)//str(b)
    end function string_string

    pure function string_text(a, b) result(s)
        type(string_t), intent(in) :: a
        character(*), intent(in) :: b
        character(len=len(a) + len(b)) :: s
        s = str(a)//b
    end function string_text

    pure function text_string(a, b) result(s)
        character(*), intent(in) :: a
        type(string_t), intent(in) :: b
        character(len=len(a) + len(b)) :: s
        s = a//str(b)
    end function text_string

    pure function text_int32(a, b) result(s)
        character(*), intent(in) :: a
        integer(int32), intent(in) :: b
        character(len=len(a) + number_length(b)) :: s
        s = a//str(b)
    end function text_int32

    pure function text_int64(a, b) result(s)
        character(*), intent(in) :: a
        integer(int64), intent(in) :: b
        character(len=len(a) + number_length(b)) :: s
        s = a//str(b)
    end function text_int64

    pure function text_real32(a, b) result(s)
        character(*), intent(in) :: a
        real(real32), intent(in) :: b
        character(len=len(a) + number_length(b)) :: s
        s = a//str(b)
    end function text_real32

    pure function text_real64(a, b) result(s)
        character(*), intent(in) :: a
        real(real64), intent(in) :: b
        character(len=len(a) + number_length(b)) :: s
        s = a//str(b)
    end function text_real64

    pure function text_logical(a, b) result(s)
        character(*), intent(in) :: a
        logical, intent(in) :: b
        character(len=len(a) + number_length(b)) :: s
        s = a//str(b)
    end function text_logical

    pure function int32_text(a, b) result(s)
        integer(int32), intent(in) :: a
        character(*), intent(in) :: b
        character(len=number_length(a) + len(b)) :: s
        s = str(a)//b
    end function int32_text

    pure function int64_text(a, b) result(s)
        integer(int64), intent(in) :: a
        character(*), intent(in) :: b
        character(len=number_length(a) + len(b)) :: s
        s = str(a)//b
    end function int64_text

    pure function real32_text(a, b) result(s)
        real(real32), intent(in) :: a
        character(*), intent(in) :: b
        character(len=number_length(a) + len(b)) :: s
        s = str(a)//b
    end function real32_text

    pure function real64_text(a, b) result(s)
        real(real64), intent(in) :: a
        character(*), intent(in) :: b
        character(len=number_length(a) + len(b)) :: s
        s = str(a)//b
    end function real64_text

    pure function logical_text(a, b) result(s)
        logical, intent(in) :: a
        character(*), intent(in) :: b
        character(len=number_length(a) + len(b)) :: s
        s = str(a)//b
    end function logical_text
    pure logical function equal_strings(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = same(str(a), str(b))
    end function equal_strings

    pure logical function equal_string_text(a, b) result(r)
        type(string_t), intent(in) :: a
        character(*), intent(in) :: b
        r = same(str(a), b)
    end function equal_string_text

    pure logical function equal_text_string(a, b) result(r)
        character(*), intent(in) :: a
        type(string_t), intent(in) :: b
        r = same(a, str(b))
    end function equal_text_string

    pure logical function different_strings(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = .not. same(str(a), str(b))
    end function different_strings

    pure logical function different_string_text(a, b) result(r)
        type(string_t), intent(in) :: a
        character(*), intent(in) :: b
        r = .not. same(str(a), b)
    end function different_string_text

    pure logical function different_text_string(a, b) result(r)
        character(*), intent(in) :: a
        type(string_t), intent(in) :: b
        r = .not. same(a, str(b))
    end function different_text_string

    pure logical function string_before(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = before(str(a), str(b))
    end function string_before

    pure logical function string_behind(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = before(str(b), str(a))
    end function string_behind

    pure logical function string_not_before(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = .not. before(str(a), str(b))
    end function string_not_before

    pure logical function string_not_behind(a, b) result(r)
        type(string_t), intent(in) :: a, b
        r = .not. before(str(b), str(a))
    end function string_not_behind

    pure logical function same(a, b)
        !! `==` would take missing letters as blanks.
        character(*), intent(in) :: a, b
        same = len(a) == len(b)
        if (same) same = a == b
    end function same

    ! ------ Lists

    pure integer function joined_length(list, separator) result(n)
        class(string_list_t), intent(in) :: list
        character(*), intent(in) :: separator
        integer :: k
        n = max(0, list%n - 1)*len(separator)
        do k = 1, list%n
            n = n + len(list%items(k))
        end do
    end function joined_length

    function list_join(self, separator) result(s)
        class(string_list_t), intent(in) :: self
        character(*), intent(in) :: separator
        character(len=joined_length(self, separator)) :: s
        integer :: k, n
        n = 0
        do k = 1, self%n
            if (k > 1) s(n + 1:n + len(separator)) = separator
            if (k > 1) n = n + len(separator)
            s(n + 1:n + len(self%items(k))) = str(self%items(k))
            n = n + len(self%items(k))
        end do
    end function list_join

    pure logical function list_has(self, s) result(has)
        class(string_list_t), intent(in) :: self
        character(*), intent(in) :: s
        integer :: k
        has = .true.
        do k = 1, self%n
            if (same(str(self%items(k)), s)) return
        end do
        has = .false.
    end function list_has

    function split(s, separator) result(parts)
        !! What stands between the separators, also if it is empty. Without one, all of `s`.
        character(*), intent(in) :: s, separator
        type(string_list_t) :: parts
        integer :: first, at
        first = 1
        do
            at = 0
            if (len(separator) > 0) at = index(s(first:), separator)
            if (at == 0) exit
            call parts%push(s(first:first + at - 2))
            first = first + at - 1 + len(separator)
        end do
        call parts%push(s(first:))
    end function split

    subroutine list_sort(self)
        !! By the bytes, so capital letters come before small ones.
        class(string_list_t), intent(inout) :: self
        character(len=:), allocatable :: last
        integer :: k
        do k = self%n / 2, 1, -1
            call sift(k, self%n)
        end do
        do k = self%n, 2, -1
            call move_alloc(self%items(k)%s, last)
            call move_alloc(self%items(1)%s, self%items(k)%s)
            call move_alloc(last, self%items(1)%s)
            call sift(1, k - 1)
        end do
    contains
        subroutine sift(first, n)
            !! Moves an item down until none below it is larger.
            integer, intent(in) :: first, n
            character(len=:), allocatable :: item
            integer :: at, below
            call move_alloc(self%items(first)%s, item)
            at = first
            do
                below = 2 * at
                if (below > n) exit
                if (below < n) then
                    if (before(self%items(below)%s, self%items(below + 1)%s)) below = below + 1
                end if
                if (.not. before(item, self%items(below)%s)) exit
                call move_alloc(self%items(below)%s, self%items(at)%s)
                at = below
            end do
            call move_alloc(item, self%items(at)%s)
        end subroutine sift
    end subroutine list_sort

    pure logical function before(a, b)
        !! The operators for text compare by the collating sequence of the
        !! compiler and take missing letters as blanks.
        character(*), intent(in) :: a, b
        integer :: k
        do k = 1, min(len(a), len(b))
            if (a(k:k) == b(k:k)) cycle
            before = iachar(a(k:k)) < iachar(b(k:k))
            return
        end do
        before = len(a) < len(b)
    end function before

    subroutine list_push(self, s)
        class(string_list_t), intent(inout) :: self
        character(*), intent(in) :: s
        type(string_list_t) :: grown
        integer :: k
        if (.not. allocated(self%items)) allocate (self%items(8))
        if (self%n == size(self%items)) then
            allocate (grown%items(2 * self%n))
            do k = 1, self%n
                call move_alloc(self%items(k)%s, grown%items(k)%s)
            end do
            call move_alloc(grown%items, self%items)
        end if
        self%n = self%n + 1
        self%items(self%n)%s = s
    end subroutine list_push

    function list_get(self, k) result(s)
        class(string_list_t), intent(in) :: self
        integer, intent(in) :: k
        character(len=len(self%items(k))) :: s
        s = self%items(k)%s
    end function list_get

    pure subroutine builder_add(self, s)
        class(builder_t), intent(inout) :: self
        character(*), intent(in) :: s
        character(len=:), allocatable :: grown
        integer :: need
        need = self%n + len(s)
        if (.not. allocated(self%buf)) allocate (character(len=max(64, need)) :: self%buf)
        if (need > len(self%buf)) then
            allocate (character(len=max(need, 2 * len(self%buf))) :: grown)
            grown(1:self%n) = self%buf(1:self%n)
            call move_alloc(grown, self%buf)
        end if
        self%buf(self%n + 1:need) = s
        self%n = need
    end subroutine builder_add

    subroutine builder_add_int(self, i)
        class(builder_t), intent(inout) :: self
        integer(int64), intent(in) :: i
        character(len=24) :: buf
        integer :: n
        call write_number(i, buf, n)
        call self%add(buf(1:n))
    end subroutine builder_add_int

    subroutine builder_add_real(self, x, digits)
        !! `x` in the shortest of fixed `digits` decimals, without trailing zeros.
        class(builder_t), intent(inout) :: self
        double precision, intent(in) :: x
        integer, intent(in) :: digits
        character(len=400) :: buf
        integer :: k
        call write_fixed(x, min(digits, 80), buf, k)
        if (index(buf(1:k), '.') > 0) then
            do while (buf(k:k) == '0')
                k = k - 1
            end do
            if (buf(k:k) == '.') k = k - 1
        end if
        call self%add(buf(1:k))
    end subroutine builder_add_real

    pure function builder_str(self) result(s)
        class(builder_t), intent(in) :: self
        character(len=self%n) :: s
        if (allocated(self%buf)) then
            s = self%buf(1:self%n)
        else
            s = ""
        end if
    end function builder_str

    subroutine builder_clear(self)
        class(builder_t), intent(inout) :: self
        self%n = 0
    end subroutine builder_clear

    pure integer function length_int32(x) result(n)
        integer(int32), intent(in) :: x
        character(len=24) :: buf
        call write_number(x, buf, n)
    end function length_int32

    pure integer function length_int64(x) result(n)
        integer(int64), intent(in) :: x
        character(len=24) :: buf
        call write_number(x, buf, n)
    end function length_int64

    pure integer function length_real32(x) result(n)
        real(real32), intent(in) :: x
        character(len=24) :: buf
        call write_number(x, buf, n)
    end function length_real32

    pure integer function length_real64(x) result(n)
        real(real64), intent(in) :: x
        character(len=24) :: buf
        call write_number(x, buf, n)
    end function length_real64

    pure integer function length_logical(x) result(n)
        logical, intent(in) :: x
        n = merge(4, 5, x)
    end function length_logical

    pure integer function length_fixed32(x, decimals) result(n)
        real(real32), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=decimals + 50) :: buf
        call write_fixed(x, decimals, buf, n)
    end function length_fixed32

    pure integer function length_fixed64(x, decimals) result(n)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=decimals + 320) :: buf
        call write_fixed(x, decimals, buf, n)
    end function length_fixed64

    pure function str_int32(x) result(s)
        integer(int32), intent(in) :: x
        character(len=number_length(x)) :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_int32

    pure function str_int64(x) result(s)
        integer(int64), intent(in) :: x
        character(len=number_length(x)) :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_int64

    pure function str_real32(x) result(s)
        real(real32), intent(in) :: x
        character(len=number_length(x)) :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_real32

    pure function str_real64(x) result(s)
        real(real64), intent(in) :: x
        character(len=number_length(x)) :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_real64

    pure function str_decimals32(x, decimals) result(s)
        real(real32), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=fixed_length(x, max(decimals, 0))) :: s
        character(len=max(decimals, 0) + 50) :: buf
        integer :: n
        call write_fixed(x, max(decimals, 0), buf, n)
        s = buf(1:n)
    end function str_decimals32

    pure function str_decimals64(x, decimals) result(s)
        real(real64), intent(in) :: x
        integer, intent(in) :: decimals
        character(len=fixed_length(x, max(decimals, 0))) :: s
        character(len=max(decimals, 0) + 320) :: buf
        integer :: n
        call write_fixed(x, max(decimals, 0), buf, n)
        s = buf(1:n)
    end function str_decimals64

    pure function str_logical(x) result(s)
        logical, intent(in) :: x
        character(len=number_length(x)) :: s
        s = trim(merge('true ', 'false', x))
    end function str_logical

    pure function to_lower(s) result(t)
        !! ASCII letters in lower case, other bytes unchanged.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 65 .and. c <= 90) t(k:k) = achar(c + 32)
        end do
    end function to_lower

    pure logical function starts_with(s, prefix)
        character(*), intent(in) :: s, prefix
        starts_with = .false.
        if (len(prefix) > len(s)) return
        starts_with = s(1:len(prefix)) == prefix
    end function starts_with

    pure logical function ends_with(s, suffix)
        character(*), intent(in) :: s, suffix
        ends_with = .false.
        if (len(suffix) > len(s)) return
        ends_with = s(len(s) - len(suffix) + 1:) == suffix
    end function ends_with

    pure integer function replaced_length(s, what, with) result(n)
        character(*), intent(in) :: s, what, with
        integer :: k, j
        n = len(s)
        k = 1
        do
            j = index(s(k:), what)
            if (j == 0 .or. len(what) == 0) return
            n = n + len(with) - len(what)
            k = k + j - 1 + len(what)
        end do
    end function replaced_length

    function replace_all(s, what, with) result(t)
        character(*), intent(in) :: s, what, with
        character(len=replaced_length(s, what, with)) :: t
        integer :: k, j, n
        k = 1
        n = 0
        do
            j = index(s(k:), what)
            if (j == 0 .or. len(what) == 0) exit
            t(n + 1:n + j - 1 + len(with)) = s(k:k + j - 2)//with
            n = n + j - 1 + len(with)
            k = k + j - 1 + len(what)
        end do
        t(n + 1:) = s(k:)
    end function replace_all

    function to_upper(s) result(res)
        character(len=*), intent(in) :: s
        character(len=len(s)) :: res
        integer :: i, c
        res = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 97 .and. c <= 122) res(i:i) = achar(c - 32)
        end do
    end function to_upper

    logical function contains_str(s, substr)
        character(len=*), intent(in) :: s
        character(len=*), intent(in) :: substr
        contains_str = index(s, substr) > 0
    end function contains_str

    integer function find_str(s, substr, start)
        character(len=*), intent(in) :: s
        character(len=*), intent(in) :: substr
        integer, intent(in) :: start
        integer :: pos
        if (start < 1 .or. start > len(s)) then
            find_str = 0
            return
        end if
        pos = index(s(start:), substr)
        if (pos == 0) then
            find_str = 0
        else
            find_str = start + pos - 1
        end if
    end function find_str

    pure integer function stripped_length(s) result(n)
        character(len=*), intent(in) :: s
        integer :: i, j
        call find_ends(s, i, j)
        n = j - i + 1
    end function stripped_length

    function strip(s) result(res)
        character(len=*), intent(in) :: s
        character(len=stripped_length(s)) :: res
        integer :: i, j
        call find_ends(s, i, j)
        res = s(i:j)
    end function strip

    pure subroutine find_ends(s, i, j)
        !! The first and the last sign that is not blank. j = i - 1 if there is none.
        character(len=*), intent(in) :: s
        integer, intent(out) :: i, j
        i = 1
        j = len(s)
        do while (i <= j)
            if (s(i:i) == ' ' .or. s(i:i) == achar(9) .or. &
                s(i:i) == achar(10) .or. s(i:i) == achar(13)) then
                i = i + 1
            else
                exit
            end if
        end do
        do while (j >= i)
            if (s(j:j) == ' ' .or. s(j:j) == achar(9) .or. &
                s(j:j) == achar(10) .or. s(j:j) == achar(13)) then
                j = j - 1
            else
                exit
            end if
        end do
    end subroutine find_ends

    function repeat_str(s, n) result(res)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        character(len=len(s)*max(n, 0)) :: res
        res = repeat(s, max(n, 0))
    end function repeat_str

end module fortstd_string
