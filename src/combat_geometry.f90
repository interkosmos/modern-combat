! Author:  Philipp Engel
! Licence: ISC
module combat_geometry
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: combat_const, only: CONST_TAU
    use :: combat_kind
    implicit none (type, external)
    private

    ! Public procedures.
    public :: geometry_angle
    public :: geometry_bearing
    public :: geometry_distance
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    elemental real(wp) function geometry_angle(angle) result(normalized)
        !! Normalize a finite angle to [0, 2π); zero is the positive x axis.
        real(wp), intent(in) :: angle

        normalized = modulo(angle, CONST_TAU)

        ! A tiny negative input can round the modulo result up to exactly 2*pi.
        if (normalized >= CONST_TAU) normalized = 0.0_wp
    end function geometry_angle

    pure subroutine geometry_bearing(vector, bearing, defined)
        !! Undefined for a zero or non-finite vector; no target direction is invented.
        real(wp), intent(in)  :: vector(2)
        real(wp), intent(out) :: bearing
        logical,  intent(out) :: defined

        bearing = 0.0_wp
        defined = .false.

        if (.not. all(ieee_is_finite(vector))) return
        if (maxval(abs(vector)) <= 0.0_wp) return

        bearing = geometry_angle(atan2(vector(2), vector(1)))
        defined = .true.
    end subroutine geometry_bearing

    pure real(wp) function geometry_distance(first, second) result(distance)
        !! Cartesian distance, avoiding the overflow of a naive sum of squares.
        real(wp), intent(in) :: first(2)
        real(wp), intent(in) :: second(2)

        real(wp) :: offset(2)

        offset   = second - first
        distance = hypot(offset(1), offset(2))
    end function geometry_distance
end module combat_geometry
