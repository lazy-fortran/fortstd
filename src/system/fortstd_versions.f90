module fortstd_versions
    !! Versions of one program, side by side in a folder of their own. A small
    !! file names the one in use, and only that file is replaced, in one step.
    !! So a complete program can be started after a failure at any moment, also
    !! on Windows, where the file of a running program cannot be replaced.
    !!
    !!     current   version in use. Without it the program of the installation
    !!     next      version offered or on trial, and how often a trial began
    !!     refused   versions that failed, one on a line
    !!     log       what happened, with times
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t, str
    use fortstd_system
    implicit none
    private

    public :: versions_current, versions_next, versions_offer, versions_try, versions_accept, versions_refuse, &
        versions_forget_next, versions_forget_current, versions_refused, versions_tell, versions_clean

    character(*), parameter :: LF = new_line('a')
    character(*), parameter :: OWN_FILES(5) = [character(8) :: 'current', 'next', 'refused', 'log', 'lock']
    integer(int64), parameter :: LONGEST_LOG = 1048576

contains

    subroutine versions_current(folder, name)
        !! '' if the program of the installation is in use.
        character(*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: name
        integer :: trials
        call read_name(folder // '/current', name, trials)
    end subroutine versions_current

    subroutine versions_next(folder, name, trials)
        !! '' if none waits. A trial that began and has no result was cut off.
        character(*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: name
        integer, intent(out) :: trials
        call read_name(folder // '/next', name, trials)
    end subroutine versions_next

    subroutine versions_offer(folder, name, status)
        !! The program `folder/name` is complete and shall be tried.
        character(*), intent(in) :: folder, name
        type(status_t), intent(out) :: status
        if (.not. usable(name)) then
            status = status_fail(STD_ERR_ARGUMENT, 'offer ' // name // ': not a name for a version')
        else if (.not. file_is_program(folder // '/' // name)) then
            status = status_fail(STD_ERR_NOT_FOUND, 'offer ' // name // ': not a program')
        else if (versions_refused(folder, name)) then
            status = status_fail(STD_ERR_DENIED, 'offer ' // name // ': it has failed before')
        else
            call write_name(folder // '/next', name, 0, status)
        end if
    end subroutine versions_offer

    subroutine versions_try(folder, name, trials, status)
        !! Its trial number `trials` begins.
        character(*), intent(in) :: folder, name
        integer, intent(in) :: trials
        type(status_t), intent(out) :: status
        call write_name(folder // '/next', name, trials, status)
    end subroutine versions_try

    subroutine versions_accept(folder, name, status)
        character(*), intent(in) :: folder, name
        type(status_t), intent(out) :: status
        call write_name(folder // '/current', name, 0, status)
        if (status%ok()) call versions_clean(folder)
    end subroutine versions_accept

    subroutine versions_refuse(folder, name, status)
        !! It is never tried again.
        character(*), intent(in) :: folder, name
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: list, next
        integer :: trials
        if (.not. versions_refused(folder, name)) then
            call read_whole(folder // '/refused', list)
            call file_write_all(folder // '/refused', list // name // LF, status, permanent=.true.)
            if (.not. status%ok()) return
        end if
        call versions_next(folder, next, trials)
        if (next == name) call versions_forget_next(folder)
    end subroutine versions_refuse

    logical function versions_refused(folder, name)
        character(*), intent(in) :: folder, name
        character(len=:), allocatable :: list
        call read_whole(folder // '/refused', list)
        versions_refused = index(LF // list, LF // name // LF) > 0
    end function versions_refused

    subroutine versions_forget_next(folder)
        character(*), intent(in) :: folder
        type(status_t) :: ignored
        call file_remove(folder // '/next', ignored)
        call versions_clean(folder)
    end subroutine versions_forget_next

    subroutine versions_forget_current(folder, status)
        !! Back to the program of the installation.
        character(*), intent(in) :: folder
        type(status_t), intent(out) :: status
        call file_remove(folder // '/current', status)
        if (status%code == STD_ERR_NOT_FOUND) status = status_t()
    end subroutine versions_forget_current

    subroutine versions_clean(folder)
        !! Removes what neither `current` nor `next` names. Not while somebody
        !! writes a new version.
        character(*), intent(in) :: folder
        character(len=:), allocatable :: current, next
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k, trials
        call versions_current(folder, current)
        call versions_next(folder, next, trials)
        if (next == current .and. len(next) > 0) call file_remove(folder // '/next', status)
        call folder_list(folder, names, kinds, status)
        if (.not. status%ok()) return
        do k = 1, names%n
            associate (name => names%items(k)%s)
                if (kinds(k) /= KIND_FILE .or. any(OWN_FILES == name)) cycle
                if (name /= current .and. name /= next .and. name /= 'log.old') &
                    call file_remove(folder // '/' // name, status)
            end associate
        end do
    end subroutine versions_clean

    subroutine versions_tell(folder, text)
        !! A line for the log. Errors are ignored, since a full disk must not
        !! stop anything here.
        character(*), intent(in) :: folder, text
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: line
        line = clock_text(time_now() / 1000000000) // ' ' // text // LF
        call file_info(folder // '/log', info, status)
        if (status%ok() .and. info%size > LONGEST_LOG) call name_rename(folder // '/log', folder // '/log.old', status)
        call file_open(file, folder // '/log', OPEN_READ_WRITE, status, CREATE_IF_MISSING)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        if (status%ok()) call file_write_at(file, info%size, line, len(line, int64), status)
        call file_close(file, status)
    end subroutine versions_tell

    ! below

    pure logical function usable(name)
        character(*), intent(in) :: name
        usable = len(name) > 0 .and. len(name) < 200 .and. scan(name, '/\:' // LF) == 0
        if (usable) usable = name(1:1) /= '.' .and. .not. any(OWN_FILES == name) .and. name /= 'log.old'
    end function usable

    subroutine read_name(file, name, trials)
        !! What cannot be understood counts as missing.
        character(*), intent(in) :: file
        character(len=:), allocatable, intent(out) :: name
        integer, intent(out) :: trials
        character(len=:), allocatable :: text
        integer :: n, iostat
        name = ''
        trials = 0
        call read_whole(file, text)
        n = index(text, LF)
        if (n == 0) return
        if (.not. usable(text(:n - 1))) return
        read (text(n + 1:), *, iostat=iostat) trials
        if (iostat == 0) name = text(:n - 1)
    end subroutine read_name

    subroutine write_name(file, name, trials, status)
        character(*), intent(in) :: file, name
        integer, intent(in) :: trials
        type(status_t), intent(out) :: status
        call file_write_all(file, name // LF // str(trials) // LF, status, permanent=.true.)
    end subroutine write_name

    subroutine read_whole(file, text)
        character(*), intent(in) :: file
        character(len=:), allocatable, intent(out) :: text
        type(status_t) :: status
        call file_read_all(file, text, status)
        if (.not. status%ok()) text = ''
    end subroutine read_whole

    pure function clock_text(seconds) result(text)
        !! Such as 2026-04-07T22:22:29Z. By civil_from_days of Howard Hinnant,
        !! chrono-Compatible Low-Level Date Algorithms.
        integer(int64), intent(in) :: seconds           ! since 1970
        character(len=20) :: text
        integer(int64) :: day, era, of_era, year, of_year, k, rest
        rest = modulo(seconds, 86400_int64)
        day = (seconds - rest) / 86400 + 719468         ! since 1 March of the year 0
        era = (day - modulo(day, 146097_int64)) / 146097
        of_era = modulo(day, 146097_int64)
        year = (of_era - of_era / 1460 + of_era / 36524 - of_era / 146096) / 365
        of_year = of_era - (365 * year + year / 4 - year / 100)
        k = (5 * of_year + 2) / 153
        year = year + era * 400 + merge(1, 0, k > 9)
        write (text, '(i4.4, 5(a, i2.2), a)') year, '-', merge(k + 3, k - 9, k < 10), '-', &
            of_year - (153 * k + 2) / 5 + 1, 'T', rest / 3600, ':', mod(rest / 60, 60_int64), ':', mod(rest, 60_int64), 'Z'
    end function clock_text

end module fortstd_versions
