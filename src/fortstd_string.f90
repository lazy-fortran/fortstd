module fortstd_string
    !! Strings of any length, lists of them, and a builder whose buffer grows
    !! geometrically, so building a string from pieces costs time linear in its
    !! length.
    use iso_fortran_env, only: int32, int64, real32, real64
    use fortstd_number, only: write_fixed, write_number
    implicit none
    private

    type, public :: string_t
        character(len=:), allocatable :: s
    end type string_t

    type, public :: string_list_t
        type(string_t), allocatable :: items(:)
        integer :: n = 0
    contains
        procedure :: push => list_push
        procedure :: get => list_get
        procedure :: sort => list_sort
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
        strip, repeat_str, split, join

    interface str
        !! A number as text: an integer, or the fewest digits that give the real back.
        module procedure str_int32, str_int64, str_real32, str_real64
    end interface str

contains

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
        type(string_t), allocatable :: grown(:)
        if (.not. allocated(self%items)) allocate (self%items(8))
        if (self%n == size(self%items)) then
            allocate (grown(2 * self%n))
            grown(1:self%n) = self%items(1:self%n)
            call move_alloc(grown, self%items)
        end if
        self%n = self%n + 1
        self%items(self%n)%s = s
    end subroutine list_push

    function list_get(self, k) result(s)
        class(string_list_t), intent(in) :: self
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        s = self%items(k)%s
    end function list_get

    subroutine builder_add(self, s)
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

    function builder_str(self) result(s)
        class(builder_t), intent(in) :: self
        character(len=:), allocatable :: s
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

    pure function str_int32(x) result(s)
        integer(int32), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_int32

    pure function str_int64(x) result(s)
        integer(int64), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_int64

    pure function str_real32(x) result(s)
        real(real32), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_real32

    pure function str_real64(x) result(s)
        real(real64), intent(in) :: x
        character(len=:), allocatable :: s
        character(len=24) :: buf
        integer :: n
        call write_number(x, buf, n)
        s = buf(1:n)
    end function str_real64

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

    function replace_all(s, what, with) result(t)
        character(*), intent(in) :: s, what, with
        character(len=:), allocatable :: t
        type(builder_t) :: b
        integer :: k, j
        k = 1
        do
            j = index(s(k:), what)
            if (j == 0 .or. len(what) == 0) exit
            call b%add(s(k:k + j - 2))
            call b%add(with)
            k = k + j - 1 + len(what)
        end do
        call b%add(s(k:))
        t = b%str()
    end function replace_all

    function to_upper(s) result(res)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: res
        integer :: i, c
        res = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 97 .and. c <= 122) res(i:i) = achar(c - 32)
        end do
    end function to_upper

    subroutine split(s, delimiter, parts, n_parts)
        character(len=*), intent(in) :: s
        character(len=*), intent(in) :: delimiter
        character(len=256), intent(out) :: parts(:)
        integer, intent(out) :: n_parts
        integer :: dlen, slen, pos, start
        dlen = len(delimiter)
        slen = len(s)
        n_parts = 0
        if (dlen == 0) then
            if (n_parts < size(parts)) then
                n_parts = 1
                parts(1) = s
            end if
            return
        end if
        start = 1
        do
            if (start > slen) then
                if (n_parts < size(parts)) then
                    n_parts = n_parts + 1
                    parts(n_parts) = ''
                end if
                exit
            end if
            pos = index(s(start:), delimiter)
            if (pos == 0) then
                if (n_parts < size(parts)) then
                    n_parts = n_parts + 1
                    parts(n_parts) = s(start:)
                end if
                exit
            end if
            if (n_parts < size(parts)) then
                n_parts = n_parts + 1
                parts(n_parts) = s(start:start + pos - 2)
            end if
            start = start + pos - 1 + dlen
        end do
    end subroutine split

    function join(parts, n_parts, delimiter) result(res)
        character(len=256), intent(in) :: parts(:)
        integer, intent(in) :: n_parts
        character(len=*), intent(in) :: delimiter
        character(len=:), allocatable :: res
        integer :: i
        res = ''
        do i = 1, n_parts
            if (i > 1) res = res // delimiter
            res = res // trim(parts(i))
        end do
    end function join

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

    function strip(s) result(res)
        character(len=*), intent(in) :: s
        character(len=:), allocatable :: res
        integer :: i, j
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
        if (i > j) then
            res = ''
        else
            res = s(i:j)
        end if
    end function strip

    function repeat_str(s, n) result(res)
        character(len=*), intent(in) :: s
        integer, intent(in) :: n
        character(len=:), allocatable :: res
        integer :: i
        res = ''
        do i = 1, n
            res = res // s
        end do
    end function repeat_str

end module fortstd_string
