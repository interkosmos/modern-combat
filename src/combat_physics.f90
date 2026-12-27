! Author:  Philipp Engel
! Licence: ISC
module combat_physics
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: combat_clock,    only: CLOCK_TICKS_PER_SECOND
    use :: combat_const,    only: CONST_TAU
    use :: combat_geometry, only: geometry_angle
    use :: combat_kind
    use :: combat_type,     only: motion_type
    implicit none (type, external)
    private

    integer(i4), parameter, public :: PHYSICS_OK    = 0
    integer(i4), parameter, public :: PHYSICS_ERROR = 1

    public :: physics_update

    private :: integrate
    private :: valid_motion
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine physics_update(motion, time, status)
        !! Advances analytically to an observation/action time; never step periodically.
        !! Controls act before their deadlines and are cleared when exhausted.
        !! Invalid time/state or unrepresentable results leave the entire input intact.
        type(motion_type), intent(inout) :: motion
        integer(i8),       intent(in)    :: time
        integer(i4),       intent(out)   :: status

        integer(i8)       :: boundary
        logical           :: valid
        real(wp)          :: seconds
        type(motion_type) :: next

        status = PHYSICS_ERROR

        if (.not. valid_motion(motion)) return
        if (time < motion%last_update)  return

        next = motion

        do while (next%last_update < time)
            boundary = time

            if (next%thrust_until > next%last_update) then
                boundary = min(boundary, next%thrust_until)
            else
                next%acceleration = 0.0_wp
            end if

            if (next%turn_until > next%last_update) then
                boundary = min(boundary, next%turn_until)
            else
                next%angular_rate = 0.0_wp
            end if

            seconds = real(boundary - next%last_update, wp) / real(CLOCK_TICKS_PER_SECOND, wp)

            call integrate(next, seconds, valid)
            if (.not. valid) return

            next%last_update = boundary

            if (boundary >= next%thrust_until) next%acceleration = 0.0_wp
            if (boundary >= next%turn_until)   next%angular_rate = 0.0_wp
        end do

        motion = next
        status = PHYSICS_OK
    end subroutine physics_update

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    pure subroutine integrate(motion, seconds, valid)
        type(motion_type), intent(inout) :: motion
        real(wp),          intent(in)    :: seconds
        logical,           intent(out)   :: valid

        real(wp) :: angle, heading, impulse, square
        real(wp) :: cosc, sinc, sincc
        real(wp) :: direction(2), perpendicular(2)

        valid = .false.
        angle = motion%angular_rate * seconds

        if (.not. ieee_is_finite(angle)) return

        heading = geometry_angle(motion%heading)

        if (abs(motion%acceleration) > 0.0_wp) then
            ! sinc  = sin(z) / z
            ! cosc  = (1 - cos(z)) / z^2
            ! sincc = (z - sin(z)) / z^2
            !
            ! Taylor limits avoid division by zero and cancellation for small turns.
            if (abs(angle) < 0.01_wp) then
                square = angle * angle

                sinc  = 1.0_wp - square * (1.0_wp / 6.0_wp - square * (1.0_wp / 120.0_wp - square * (1.0_wp / 5040.0_wp - square / 362880.0_wp)))
                cosc  = 0.5_wp - square * (1.0_wp / 24.0_wp - square * (1.0_wp / 720.0_wp - square * (1.0_wp / 40320.0_wp - square / 3628800.0_wp)))
                sincc = angle * (1.0_wp / 6.0_wp - square * (1.0_wp / 120.0_wp - square * (1.0_wp / 5040.0_wp - square * (1.0_wp / 362880.0_wp - square / 39916800.0_wp))))
            else
                sinc  = sin(angle) / angle
                cosc  = 0.5_wp * (sin(0.5_wp * angle) / (0.5_wp * angle))**2
                sincc = (1.0_wp - sinc) / angle
            end if

            direction     = [ cos(heading),  sin(heading) ]
            perpendicular = [ -direction(2), direction(1) ]
            impulse       = motion%acceleration * seconds

            motion%position = motion%position + seconds * (motion%velocity + impulse * (cosc * direction + sincc * perpendicular))
            motion%velocity = motion%velocity + impulse * (sinc * direction + angle * cosc * perpendicular)
        else
            motion%position = motion%position + seconds * motion%velocity
        end if

        motion%heading = geometry_angle(heading + modulo(angle, CONST_TAU))
        valid          = valid_motion(motion)
    end subroutine integrate

    pure logical function valid_motion(motion) result(valid)
        type(motion_type), intent(in) :: motion

        valid = .false.

        if (.not. all(ieee_is_finite(motion%position))) return
        if (.not. all(ieee_is_finite(motion%velocity))) return

        if (.not. ieee_is_finite(motion%heading))      return
        if (.not. ieee_is_finite(motion%acceleration)) return
        if (.not. ieee_is_finite(motion%angular_rate)) return

        if (min(motion%last_update, motion%thrust_until, motion%turn_until) < 0_i8) return

        valid = .true.
    end function valid_motion
end module combat_physics
