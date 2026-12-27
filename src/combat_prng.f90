! Author:  Philipp Engel
! Licence: ISC
module combat_prng
    use :: combat_kind
    implicit none (type, external)
    private

    integer(i4), parameter, public :: PRNG_OK    = 0
    integer(i4), parameter, public :: PRNG_ERROR = 1

    public :: prng_init
    public :: prng_real
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine prng_init(status, seed)
        !! Initialize the single process-wide intrinsic generator before
        !! drawing. A specified non-negative seed is repeatable for the same
        !! compiler/runtime. Failure leaves the previous generator state
        !! untouched.
        integer(i4),           intent(out) :: status
        integer(i8), optional, intent(in)  :: seed

        ! `random_seed()` requires default integers, even when project kinds differ.
        integer              :: allocation_status, count, i
        integer, allocatable :: values(:)
        integer(i8)          :: divisor

        status = PRNG_ERROR

        if (present(seed)) then
            if (seed < 0_i8) return

            call random_seed(size=count)
            if (count <= 0) return

            ! The seed-vector length belongs to the compiler, not the game limits.
            ! This temporary allocation is released automatically on return.
            allocate(values(count), stat=allocation_status)
            if (allocation_status /= 0) return

            do i = 1, count
                ! Encode the full int64 input using different positive moduli; do not
                ! narrow the supplied seed to a default integer before conversion.
                divisor   = int(huge(0), i8) - int(i, i8) + 1_i8
                values(i) = int(modulo(seed, divisor))
            end do

            call random_seed(put=values)
        else
            call random_init(repeatable=.false., image_distinct=.true.)
        end if

        status = PRNG_OK
    end subroutine prng_init

    real(wp) function prng_real() result(value)
        !! Draw in [0, 1). Call `prng_init()` successfully before the first draw.
        call random_number(value)
    end function prng_real
end module combat_prng
