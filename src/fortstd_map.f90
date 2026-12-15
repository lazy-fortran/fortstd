module fortstd_map
    !! Hash maps to `int64` values, which are usually indices into arrays that
    !! hold the objects: from byte strings (`str_map_t`) and from `int64`
    !! (`int_map_t`). Open addressing with linear probing, the table doubles
    !! at half load.
    use iso_fortran_env, only: int64
    implicit none
    private

    type, public :: str_map_t
        integer(int64), allocatable :: hash(:), val(:)
        integer, allocatable :: off(:), klen(:)
        character(len=:), allocatable :: keys
        integer :: used = 0, count = 0
    contains
        procedure :: set => str_set
        procedure :: get => str_get
        procedure :: has => str_has
    end type str_map_t

    type, public :: int_map_t
        integer(int64), allocatable :: key(:), val(:)
        logical, allocatable :: full(:)
        integer :: count = 0
    contains
        procedure :: set => int_set
        procedure :: get => int_get
        procedure :: has => int_has
    end type int_map_t

    public :: fnv1a

contains

    pure integer(int64) function fnv1a(s) result(h)
        !! 32-bit FNV-1a, computed in int64 so that no product overflows.
        character(*), intent(in) :: s
        integer(int64), parameter :: PRIME = 16777619_int64, M32 = 4294967295_int64
        integer :: k
        h = 2166136261_int64
        do k = 1, len(s)
            h = ieor(h, int(iachar(s(k:k)), int64))
            h = iand(h * PRIME, M32)
        end do
    end function fnv1a

    subroutine str_grow(self)
        class(str_map_t), intent(inout) :: self
        integer(int64), allocatable :: oh(:), ov(:)
        integer, allocatable :: oo(:), ol(:)
        integer :: k, cap
        cap = 16
        if (allocated(self%hash)) then
            cap = 2 * size(self%hash)
            call move_alloc(self%hash, oh)
            call move_alloc(self%val, ov)
            call move_alloc(self%off, oo)
            call move_alloc(self%klen, ol)
        end if
        allocate (self%hash(cap), self%val(cap), self%off(cap), self%klen(cap))
        self%off = 0
        if (.not. allocated(self%keys)) allocate (character(len=256) :: self%keys)
        if (.not. allocated(oh)) return
        do k = 1, size(oh)
            if (oo(k) > 0) call place(self, oh(k), oo(k), ol(k), ov(k))
        end do
    end subroutine str_grow

    subroutine place(self, h, off, klen, v)
        class(str_map_t), intent(inout) :: self
        integer(int64), intent(in) :: h, v
        integer, intent(in) :: off, klen
        integer :: k
        k = slot0(h, size(self%hash))
        do while (self%off(k) > 0)
            k = merge(1, k + 1, k == size(self%hash))
        end do
        self%hash(k) = h
        self%off(k) = off
        self%klen(k) = klen
        self%val(k) = v
    end subroutine place

    pure integer function slot0(h, cap) result(k)
        integer(int64), intent(in) :: h
        integer, intent(in) :: cap
        k = int(modulo(h, int(cap, int64))) + 1
    end function slot0

    integer function str_find(self, key, h) result(k)
        !! Slot of `key`, or the negative of the free slot where it belongs.
        class(str_map_t), intent(in) :: self
        character(*), intent(in) :: key
        integer(int64), intent(in) :: h
        k = slot0(h, size(self%hash))
        do while (self%off(k) > 0)
            if (self%hash(k) == h .and. self%klen(k) == len(key)) then
                if (self%keys(self%off(k):self%off(k) + len(key) - 1) == key) return
            end if
            k = merge(1, k + 1, k == size(self%hash))
        end do
        k = -k
    end function str_find

    subroutine str_set(self, key, v)
        class(str_map_t), intent(inout) :: self
        character(*), intent(in) :: key
        integer(int64), intent(in) :: v
        character(len=:), allocatable :: grown
        integer(int64) :: h
        integer :: k
        if (.not. allocated(self%hash)) call str_grow(self)
        if (2 * (self%count + 1) > size(self%hash)) call str_grow(self)
        h = fnv1a(key)
        k = str_find(self, key, h)
        if (k > 0) then
            self%val(k) = v
            return
        end if
        if (self%used + len(key) + 1 > len(self%keys)) then
            allocate (character(len=2 * (self%used + len(key)) + 1) :: grown)
            grown(1:self%used) = self%keys(1:self%used)
            call move_alloc(grown, self%keys)
        end if
        self%keys(self%used + 1:self%used + len(key)) = key
        call place(self, h, self%used + 1, len(key), v)
        self%used = self%used + len(key) + 1
        self%count = self%count + 1
    end subroutine str_set

    logical function str_get(self, key, v) result(found)
        class(str_map_t), intent(in) :: self
        character(*), intent(in) :: key
        integer(int64), intent(out) :: v
        integer :: k
        v = 0
        found = .false.
        if (.not. allocated(self%hash)) return
        k = str_find(self, key, fnv1a(key))
        found = k > 0
        if (found) v = self%val(k)
    end function str_get

    logical function str_has(self, key)
        class(str_map_t), intent(in) :: self
        character(*), intent(in) :: key
        integer(int64) :: v
        str_has = self%get(key, v)
    end function str_has

    pure integer(int64) function mix(x) result(h)
        !! Spreads consecutive integers over the table (multiplicative hashing
        !! of the folded 32-bit value, below 2**63 so nothing overflows).
        integer(int64), intent(in) :: x
        integer(int64), parameter :: M32 = 4294967295_int64
        h = ieor(iand(x, M32), iand(ishft(x, -32), M32))
        h = iand(h * 1597334677_int64, M32)
        h = ieor(h, ishft(h, -16))
    end function mix

    subroutine int_grow(self)
        class(int_map_t), intent(inout) :: self
        integer(int64), allocatable :: ok(:), ov(:)
        logical, allocatable :: of(:)
        integer :: k, cap
        cap = 16
        if (allocated(self%key)) then
            cap = 2 * size(self%key)
            call move_alloc(self%key, ok)
            call move_alloc(self%val, ov)
            call move_alloc(self%full, of)
        end if
        allocate (self%key(cap), self%val(cap), self%full(cap))
        self%full = .false.
        self%count = 0
        if (.not. allocated(ok)) return
        do k = 1, size(ok)
            if (of(k)) call self%set(ok(k), ov(k))
        end do
    end subroutine int_grow

    integer function int_find(self, key) result(k)
        class(int_map_t), intent(in) :: self
        integer(int64), intent(in) :: key
        k = slot0(mix(key), size(self%key))
        do while (self%full(k))
            if (self%key(k) == key) return
            k = merge(1, k + 1, k == size(self%key))
        end do
        k = -k
    end function int_find

    recursive subroutine int_set(self, key, v)
        class(int_map_t), intent(inout) :: self
        integer(int64), intent(in) :: key, v
        integer :: k
        if (.not. allocated(self%key)) call int_grow(self)
        if (2 * (self%count + 1) > size(self%key)) call int_grow(self)
        k = int_find(self, key)
        if (k < 0) then
            k = -k
            self%full(k) = .true.
            self%key(k) = key
            self%count = self%count + 1
        end if
        self%val(k) = v
    end subroutine int_set

    logical function int_get(self, key, v) result(found)
        class(int_map_t), intent(in) :: self
        integer(int64), intent(in) :: key
        integer(int64), intent(out) :: v
        integer :: k
        v = 0
        found = .false.
        if (.not. allocated(self%key)) return
        k = int_find(self, key)
        found = k > 0
        if (found) v = self%val(k)
    end function int_get

    logical function int_has(self, key)
        class(int_map_t), intent(in) :: self
        integer(int64), intent(in) :: key
        integer(int64) :: v
        int_has = self%get(key, v)
    end function int_has

end module fortstd_map
