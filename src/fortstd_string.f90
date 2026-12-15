module fortstd_string
    !! Strings of any length, lists of them, and a builder whose buffer grows
    !! geometrically, so building a string from pieces costs time linear in its
    !! length.
    use iso_fortran_env, only: int64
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

    public :: str, to_lower, starts_with, ends_with, replace_all

contains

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
        call self%add(str(i))
    end subroutine builder_add_int

    subroutine builder_add_real(self, x, digits)
        !! `x` in the shortest of fixed `digits` decimals, without trailing zeros.
        class(builder_t), intent(inout) :: self
        double precision, intent(in) :: x
        integer, intent(in) :: digits
        character(len=48) :: buf
        character(len=16) :: fmt
        integer :: k
        write (fmt, '(a, i0, a)') '(f0.', digits, ')'
        write (buf, fmt) x
        buf = adjustl(buf)
        k = len_trim(buf)
        if (index(buf(1:k), '.') > 0) then
            do while (buf(k:k) == '0')
                k = k - 1
            end do
            if (buf(k:k) == '.') k = k - 1
        end if
        if (buf(1:1) == '.') then
            call self%add('0' // buf(1:k))
        else if (buf(1:2) == '-.') then
            call self%add('-0' // buf(2:k))
        else
            call self%add(buf(1:k))
        end if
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

    function str(i) result(s)
        !! Decimal digits of an integer.
        integer(int64), intent(in) :: i
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function str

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

end module fortstd_string
