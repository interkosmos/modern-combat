! Author:  Philipp Engel
! Licence: ISC
module combat_clock
    use :: combat_kind
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: CLOCK_OK    = 0
    integer(i4), parameter, public :: CLOCK_ERROR = 1

    ! All timestamps are integer microseconds since clock initialisation.
    integer(i8), parameter, public :: CLOCK_TICKS_PER_SECOND = 1000000_i8
    integer(i4), parameter, public :: CLOCK_TIMESTAMP_LEN    = 25

    character(*), parameter, public :: CLOCK_DEFAULT_TIMESTAMP = '1970-01-01T00:00:00+00:00'

    ! Private parameters.
    ! Largest integer safely multiplied by the timestamp scale. Remove the remainder explicitly so the compile-time division is exact.
    integer(i8), parameter :: MAX_SCALABLE = (huge(0_i8) - modulo(huge(0_i8), CLOCK_TICKS_PER_SECOND)) / CLOCK_TICKS_PER_SECOND

    ! Public derived types.
    type, public :: clock_type
        private
        integer(i8) :: count_max   = 0_i8
        integer(i8) :: count_rate  = 0_i8
        integer(i8) :: last_count  = 0_i8
        integer(i8) :: origin      = 0_i8
        integer(i8) :: time        = 0_i8
        logical     :: initialized = .false.
        logical     :: testing     = .false.
    end type clock_type

    public :: clock_advance
    public :: clock_init
    public :: clock_now
    public :: clock_timestamp
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine clock_advance(clock, ticks, status)
        !! Advance only a deterministic clock; rejected requests preserve its time.
        type(clock_type), intent(inout) :: clock
        integer(i8),      intent(in)    :: ticks
        integer(i4),      intent(out)   :: status

        status = CLOCK_ERROR

        if (.not. clock%initialized .or. .not. clock%testing) return
        if (ticks < 0_i8) return
        if (ticks > huge(ticks) - clock%time) return

        clock%time = clock%time + ticks

        status = CLOCK_OK
    end subroutine clock_advance

    subroutine clock_init(clock, status, test_time)
        !! Start a new time domain at zero, or at test_time in deterministic mode.
        !! Do not reinitialize a clock while retaining timestamps from its old domain.
        type(clock_type),      intent(out) :: clock
        integer(i4),           intent(out) :: status
        integer(i8), optional, intent(in)  :: test_time

        integer(i8) :: count, count_max, count_rate

        status = CLOCK_ERROR

        if (present(test_time)) then
            if (test_time < 0) return

            clock%time    = test_time
            clock%testing = .true.
        else
            call system_clock(count, count_rate, count_max)

            if (count < 0 .or. count_rate <= 0 .or. count_max <= 0) return
            if (count > count_max) return

            clock%count_max  = count_max
            clock%count_rate = count_rate
            clock%last_count = count
            clock%origin     = count
        end if

        clock%initialized = .true.

        status = CLOCK_OK
    end subroutine clock_init

    subroutine clock_now(clock, time, status)
        !! GNU Fortran uses the monotonic system clock on supported FreeBSD/Linux.
        !! Counter wrap, regression, or changed clock parameters report `CLOCK_ERROR`;
        !! they never become a guessed elapsed interval. Output retains the last time.
        type(clock_type), intent(inout) :: clock
        integer(i8),      intent(out)   :: time
        integer(i4),      intent(out)   :: status

        integer(i8) :: count, count_max, count_rate
        integer(i8) :: elapsed, fraction, remainder, seconds

        time = clock%time

        status = CLOCK_ERROR
        if (.not. clock%initialized) return

        if (.not. clock%testing) then
            call system_clock(count, count_rate, count_max)

            if (count_rate /= clock%count_rate .or. count_max /= clock%count_max) return
            if (count < clock%last_count .or. count > count_max) return

            elapsed   = count - clock%origin
            seconds   = elapsed / count_rate
            remainder = modulo(elapsed, count_rate)

            if (seconds > MAX_SCALABLE) return

            ! Exact integer conversion for ordinary clock rates (including 1 GHz).
            ! For exceptional rates, the fractional conversion is bounded to < 1 s.
            if (remainder <= MAX_SCALABLE) then
                fraction = remainder * CLOCK_TICKS_PER_SECOND / count_rate
            else
                fraction = int(real(remainder, wp) / real(count_rate, wp) * real(CLOCK_TICKS_PER_SECOND, wp), i8)
                fraction = min(fraction, CLOCK_TICKS_PER_SECOND - 1)
            end if

            time = seconds * CLOCK_TICKS_PER_SECOND

            if (fraction > huge(time) - time) then
                time = clock%time
                return
            end if

            time = time + fraction

            clock%last_count = count
            clock%time       = time
        end if

        status = CLOCK_OK
    end subroutine clock_now

    subroutine clock_timestamp(text, status)
        !! Local calendar time, including the actual UTC offset. Requires 25
        !! characters. Independent of elapsed time and deterministic clock state.
        character(*), intent(out) :: text
        integer(i4),  intent(out) :: status

        character(8)  :: date
        character(10) :: time
        character(5)  :: zone

        text   = ''
        status = CLOCK_ERROR

        if (len(text) < 25) return

        call date_and_time(date=date, time=time, zone=zone)
        if (len_trim(date) /= 8 .or. len_trim(time) /= 10 .or. len_trim(zone) /= 5) return

        text = date(1:4) // '-' // date(5:6) // '-' // date(7:8) // 'T' // &
               time(1:2) // ':' // time(3:4) // ':' // time(5:6) //        &
               zone(1:3) // ':' // zone(4:5)

        status = CLOCK_OK
    end subroutine clock_timestamp
end module combat_clock
