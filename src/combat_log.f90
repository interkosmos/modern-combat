! Author:  Philipp Engel
! Licence: ISC
module combat_log
    use, intrinsic :: iso_fortran_env, only: stderr => error_unit, stdout => output_unit
    use :: combat_clock
    use :: combat_kind
    implicit none (type, external)
    private

    ! Public procedures.
    public :: log_error
    public :: log_info

    ! Private procedures.
    private :: write_record
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine log_error(message)
        character(*), intent(in) :: message

        call write_record(stderr, 'ERROR', message)
    end subroutine log_error

    subroutine log_info(message)
        character(*), intent(in) :: message

        call write_record(stdout, 'INFO', message)
    end subroutine log_info

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    subroutine write_record(unit, level, message)
        integer(i4),  intent(in) :: unit
        character(*), intent(in) :: level
        character(*), intent(in) :: message

        character(CLOCK_TIMESTAMP_LEN) :: timestamp
        integer(i4)                    :: io_status, status

        call clock_timestamp(timestamp, status)
        if (status /= CLOCK_OK) timestamp = CLOCK_DEFAULT_TIMESTAMP

        ! Logging failure must not terminate the process or recurse into logging.
        write (unit, '(a, 1x, a, 1x, a)', iostat=io_status) trim(timestamp), level, trim(message)
        if (io_status /= 0) return

        flush (unit, iostat=io_status)
    end subroutine write_record
end module combat_log
