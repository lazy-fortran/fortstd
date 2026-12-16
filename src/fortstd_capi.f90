module fortstd_capi
    !! Helpers for C interfaces of Fortran libraries: C strings to and from
    !! Fortran strings, and tables of integer handles that check every
    !! handle a caller passes. A handle names a slot and the generation of
    !! its use, so a handle of a closed object, of another table or a made-up
    !! number is refused instead of reaching freed or foreign data. Each
    !! table keeps the last error message, and one for each handle.
    use iso_c_binding, only: c_char, c_null_char, c_size_t, c_int
    implicit none
    private

    public :: c_string, c_copy_out
    public :: handle_table_t, HANDLE_NONE

    integer(c_int), parameter :: HANDLE_NONE = 0
    ! a handle is slot + SLOTS * generation, generations 1 to 32767
    integer, parameter :: SLOTS = 65536, MAX_GENERATION = 32767

    type :: entry_t
        logical :: used = .false.
        integer :: generation = 0
        character(len=:), allocatable :: error
    end type entry_t

    type :: handle_table_t
        !! Open objects of a C interface: `open` gives a slot and its
        !! handle, `slot` checks a handle and gives its slot (0 when the
        !! handle is not open in this table), `close` ends it. The slot
        !! indexes the caller's own array of objects.
        type(entry_t), allocatable :: entries(:)
        integer :: tag = 0                  ! tells tables apart
        character(len=:), allocatable :: last_error
    contains
        procedure :: open => table_open
        procedure :: slot => table_slot
        procedure :: close => table_close
        procedure :: fail => table_fail
        procedure :: error => table_error
        procedure :: count => table_count
    end type handle_table_t

    integer, save :: next_tag = 0

contains

    function c_string(s) result(f)
        !! The text of a NUL-terminated C string.
        character(kind=c_char), intent(in) :: s(*)
        character(len=:), allocatable :: f
        integer :: n, k
        n = 0
        do while (s(n + 1) /= c_null_char)
            n = n + 1
        end do
        allocate (character(len=n) :: f)
        do k = 1, n
            f(k:k) = s(k)
        end do
    end function c_string

    subroutine c_copy_out(text, out, cap, needed)
        !! `text` into a caller's buffer of `cap` bytes, NUL-terminated and cut
        !! to fit; `needed` is the size the whole text with its NUL takes.
        character(*), intent(in) :: text
        character(kind=c_char), intent(out) :: out(*)
        integer(c_size_t), intent(in) :: cap
        integer(c_size_t), intent(out) :: needed
        integer :: k, n
        needed = int(len(text) + 1, c_size_t)
        if (cap < 1) return
        n = int(min(int(len(text), c_size_t), cap - 1))
        do k = 1, n
            out(k) = text(k:k)
        end do
        out(n + 1) = c_null_char
    end subroutine c_copy_out

    integer(c_int) function table_open(self, slot) result(handle)
        !! A new handle and its slot (the lowest free one).
        class(handle_table_t), intent(inout) :: self
        integer, intent(out) :: slot
        type(entry_t), allocatable :: grown(:)
        integer :: k
        if (self%tag == 0) then
            next_tag = mod(next_tag, MAX_GENERATION) + 1
            self%tag = next_tag
        end if
        if (.not. allocated(self%entries)) allocate (self%entries(8))
        slot = 0
        do k = 1, size(self%entries)
            if (.not. self%entries(k)%used) then
                slot = k
                exit
            end if
        end do
        if (slot == 0) then
            if (size(self%entries) >= SLOTS - 1) then
                handle = HANDLE_NONE
                call self%fail(HANDLE_NONE, "no free handle")
                return
            end if
            allocate (grown(min(SLOTS - 1, 2 * size(self%entries))))
            grown(1:size(self%entries)) = self%entries
            slot = size(self%entries) + 1
            call move_alloc(grown, self%entries)
        end if
        associate (e => self%entries(slot))
            ! generations start at the table's tag, so tables give different handles
            if (e%generation == 0) e%generation = self%tag
            e%generation = mod(e%generation, MAX_GENERATION) + 1
            e%used = .true.
            e%error = ""
            handle = int(slot + SLOTS * e%generation, c_int)
        end associate
    end function table_open

    integer function table_slot(self, handle) result(slot)
        !! The slot of an open handle of this table, else 0 (and the table's
        !! last error says why).
        class(handle_table_t), intent(inout) :: self
        integer(c_int), intent(in) :: handle
        integer :: k, g
        slot = 0
        if (handle <= 0 .or. .not. allocated(self%entries)) then
            call self%fail(HANDLE_NONE, "not a handle of this library")
            return
        end if
        k = mod(int(handle), SLOTS)
        g = int(handle) / SLOTS
        if (k < 1 .or. k > size(self%entries)) then
            call self%fail(HANDLE_NONE, "not a handle of this library")
            return
        end if
        if (.not. self%entries(k)%used .or. self%entries(k)%generation /= g) then
            call self%fail(HANDLE_NONE, "the handle is closed or not one of this library")
            return
        end if
        slot = k
    end function table_slot

    logical function table_close(self, handle) result(ok)
        !! The handle closed; false (with the last error set) for a handle
        !! that is not open.
        class(handle_table_t), intent(inout) :: self
        integer(c_int), intent(in) :: handle
        integer :: k
        k = self%slot(handle)
        ok = k > 0
        if (.not. ok) return
        self%entries(k)%used = .false.
        self%entries(k)%error = ""
    end function table_close

    subroutine table_fail(self, handle, message)
        !! An error of `handle` (HANDLE_NONE for the table's own), kept as the
        !! table's last error and the handle's.
        class(handle_table_t), intent(inout) :: self
        integer(c_int), intent(in) :: handle
        character(*), intent(in) :: message
        integer :: k
        self%last_error = message
        if (handle <= 0 .or. .not. allocated(self%entries)) return
        k = mod(int(handle), SLOTS)
        if (k < 1 .or. k > size(self%entries)) return
        if (self%entries(k)%used .and. self%entries(k)%generation == int(handle) / SLOTS) &
            self%entries(k)%error = message
    end subroutine table_fail

    function table_error(self, handle) result(message)
        !! The last error of an open `handle`, else the table's last error.
        class(handle_table_t), intent(in) :: self
        integer(c_int), intent(in) :: handle
        character(len=:), allocatable :: message
        integer :: k
        message = ""
        if (allocated(self%last_error)) message = self%last_error
        if (handle <= 0 .or. .not. allocated(self%entries)) return
        k = mod(int(handle), SLOTS)
        if (k < 1 .or. k > size(self%entries)) return
        if (.not. self%entries(k)%used .or. self%entries(k)%generation /= int(handle) / SLOTS) return
        if (allocated(self%entries(k)%error)) message = self%entries(k)%error
    end function table_error

    integer function table_count(self) result(n)
        !! The handles open.
        class(handle_table_t), intent(in) :: self
        n = 0
        if (allocated(self%entries)) n = count(self%entries%used)
    end function table_count

end module fortstd_capi
