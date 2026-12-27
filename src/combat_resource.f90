! Author:  Philipp Engel
! Licence: ISC
module combat_resource
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: combat_clock, only: CLOCK_TICKS_PER_SECOND
    use :: combat_const
    use :: combat_kind
    use :: combat_type,  only: ship_type
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: RESOURCE_OK    = 0
    integer(i4), parameter, public :: RESOURCE_ERROR = 1

    ! Private parameters.
    real(wp), parameter :: ENERGY_PER_THRUST =   25.0_wp
    real(wp), parameter :: HEAT_COOL_RATE    =   20.0_wp
    real(wp), parameter :: HEAT_THRUST_RATE  =   35.0_wp
    real(wp), parameter :: OVERHEAT_LIMIT    = 5000.0_wp
    real(wp), parameter :: SHIELD_DRAIN_RATE =    0.5_wp

    ! Public procedures.
    public :: resource_set_repair
    public :: resource_set_shield
    public :: resource_update

    ! Private procedures.
    private :: advance_interval
    private :: repair_damage
    private :: next_repair_boundary
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine resource_set_repair(ship, first, second, status)
        type(ship_type), intent(inout) :: ship
        real(wp),        intent(in)    :: first
        real(wp),        intent(in)    :: second
        integer(i4),     intent(out)   :: status

        status = RESOURCE_ERROR

        if (.not. ieee_is_finite(first) .or. .not. ieee_is_finite(second)) return
        if (min(first, second) < 0.0_wp .or. first + second > CONST_REPAIR_RATE_TOTAL) return

        ship%repair_rate = [ CONST_REPAIR_RATE_TOTAL - first - second, first, second ]

        status = RESOURCE_OK
    end subroutine resource_set_repair

    pure subroutine resource_set_shield(ship, shield, power, status)
        type(ship_type), intent(inout) :: ship
        integer(i4),     intent(in)    :: shield
        integer(i4),     intent(in)    :: power
        integer(i4),     intent(out)   :: status

        status = RESOURCE_ERROR
        if (shield < 1 .or. shield > 2 .or. power < 0 .or. power > CONST_MAX_SHIELD_POWER) return

        ship%desired_shield(shield) = power
        ship%shield_power(shield)   = min(power, (CONST_MAX_DAMAGE - ship%shield_damage(shield)) / 4)

        status = RESOURCE_OK
    end subroutine resource_set_shield

    pure subroutine resource_update(ship, time, status)
        !! Lazy elapsed-time accounting; motion holds the thrust deadline at the
        !! start of this interval.
        type(ship_type), intent(inout) :: ship
        integer(i8),     intent(in)    :: time
        integer(i4),     intent(out)   :: status

        integer(i8)     :: boundary, injury_time, start_time, ticks
        real(wp)        :: heat_rate, old_heat, rate, seconds, thrust_seconds
        type(ship_type) :: next

        status = RESOURCE_ERROR

        if (time < ship%motion%last_update) return
        if (any(ship%repair_rate < 0.0_wp)) return
        if (sum(ship%repair_rate) > CONST_REPAIR_RATE_TOTAL + 16.0_wp * epsilon(1.0_wp)) return
        if (.not. all(ieee_is_finite(ship%repair_rate))) return
        if (any(ship%shield_power < 0) .or. any(ship%shield_power > CONST_MAX_SHIELD_POWER)) return
        if (ship%damage < 0 .or. ship%damage >= CONST_MAX_DAMAGE) return
        if (any(ship%shield_damage < 0) .or. any(ship%shield_damage > CONST_MAX_DAMAGE)) return
        if (ship%energy < 0 .or. ship%heat < 0 .or. ship%repair_until < 0_i8) return

        next = ship

        start_time = ship%motion%last_update

        do while (start_time < time)
            boundary    = time
            injury_time = -1_i8

            if (next%motion%thrust_until > start_time) boundary = min(boundary, next%motion%thrust_until)
            if (next%repair_until > start_time)        boundary = min(boundary, next%repair_until)

            if (start_time >= next%repair_until) call next_repair_boundary(next, start_time, boundary)

            old_heat  = real(next%heat, wp) + next%heat_fraction
            heat_rate = -HEAT_COOL_RATE

            if (start_time < next%motion%thrust_until) then
                heat_rate = heat_rate + HEAT_THRUST_RATE * abs(next%motion%acceleration)
            end if

            if (heat_rate > 0.0_wp) then
                seconds = real(boundary - start_time, wp) / real(CLOCK_TICKS_PER_SECOND, wp)

                if (old_heat + heat_rate * seconds >= real(CONST_ENGINE_FAILURE_HEAT, wp)) then
                    ticks = max(1_i8, ceiling((real(CONST_ENGINE_FAILURE_HEAT, wp) - old_heat) * real(CLOCK_TICKS_PER_SECOND, wp) / heat_rate, kind=i8))

                    if (ticks <= boundary - start_time) then
                        injury_time = start_time + ticks
                        boundary    = injury_time
                    end if
                end if
            end if

            seconds = real(boundary - start_time, wp) / real(CLOCK_TICKS_PER_SECOND, wp)

            thrust_seconds = 0.0_wp
            if (start_time < next%motion%thrust_until) thrust_seconds = seconds

            rate = abs(next%motion%acceleration)
            call advance_interval(next, seconds, thrust_seconds, rate, (start_time >= next%repair_until))

            start_time = boundary

            if (start_time == injury_time) then
                next%damage        = min(CONST_MAX_DAMAGE - 1_i4, next%damage + CONST_ENGINE_INJURY)
                next%heat          = CONST_ENGINE_RESET_HEAT
                next%heat_fraction = 0.0_wp
                next%repair_credit = 0.0_wp

                if (start_time > huge(start_time) - int(CONST_REPAIR_DELAY, i8) * CLOCK_TICKS_PER_SECOND) return

                next%repair_until        = start_time + int(CONST_REPAIR_DELAY, i8) * CLOCK_TICKS_PER_SECOND
                next%motion%thrust_until = start_time
                next%engine_failed       = .true.
                next%engine_notice       = .true.
            end if
        end do

        if (.not. ieee_is_finite(next%energy_fraction))    return
        if (.not. ieee_is_finite(next%heat_fraction))      return
        if (.not. all(ieee_is_finite(next%repair_credit))) return

        ship%energy              = next%energy
        ship%energy_fraction     = next%energy_fraction
        ship%heat                = next%heat
        ship%heat_fraction       = next%heat_fraction
        ship%damage              = next%damage
        ship%shield_damage       = next%shield_damage
        ship%shield_power        = next%shield_power
        ship%repair_credit       = next%repair_credit
        ship%repair_until        = next%repair_until
        ship%motion%thrust_until = next%motion%thrust_until
        ship%engine_failed       = next%engine_failed
        ship%engine_notice       = next%engine_notice

        status = RESOURCE_OK
    end subroutine resource_update

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    pure subroutine advance_interval(ship, seconds, thrust_seconds, acceleration, repairing)
        type(ship_type), intent(inout) :: ship
        real(wp),        intent(in)    :: seconds
        real(wp),        intent(in)    :: thrust_seconds
        real(wp),        intent(in)    :: acceleration
        logical,         intent(in)    :: repairing

        integer(i4) :: index, used
        real(wp)    :: charge, heat, heat_rate, old_heat, overheat_seconds

        old_heat = real(ship%heat, wp) + ship%heat_fraction

        heat_rate = -HEAT_COOL_RATE
        if (seconds > 0.0_wp) heat_rate = heat_rate + HEAT_THRUST_RATE * acceleration * thrust_seconds / seconds

        heat = max(0.0_wp, old_heat + heat_rate * seconds)

        overheat_seconds = 0.0_wp

        if (old_heat >= OVERHEAT_LIMIT .and. heat >= OVERHEAT_LIMIT) then
            overheat_seconds = seconds
        else if (old_heat < OVERHEAT_LIMIT .and. heat > OVERHEAT_LIMIT) then
            overheat_seconds = seconds - (OVERHEAT_LIMIT - old_heat) / heat_rate
        else if (old_heat > OVERHEAT_LIMIT .and. heat < OVERHEAT_LIMIT) then
            overheat_seconds = (old_heat - OVERHEAT_LIMIT) / (-heat_rate)
        end if

        if (heat >= real(huge(0_i4), wp)) then
            ship%heat          = huge(0_i4)
            ship%heat_fraction = 0.0_wp
        else
            ship%heat          = int(heat, i4)
            ship%heat_fraction = heat - real(ship%heat, wp)
        end if

        ! The original charges half the sum of shield powers per second and 25 per unit thrust impulse.
        charge = SHIELD_DRAIN_RATE * real(sum(ship%shield_power), wp) * seconds + ENERGY_PER_THRUST * (acceleration * thrust_seconds + overheat_seconds)
        charge = charge + ship%energy_fraction

        if (charge >= real(ship%energy, wp)) then
            ship%energy          = 0
            ship%energy_fraction = 0.0_wp
        else
            used = int(charge, i4)

            ship%energy          = ship%energy - used
            ship%energy_fraction = charge - real(used, wp)
        end if

        if (.not. repairing) return

        call repair_damage(ship%damage, ship%repair_credit(1), ship%repair_rate(1) * seconds)

        do index = 1, 2
            call repair_damage(ship%shield_damage(index), ship%repair_credit(index + 1), ship%repair_rate(index + 1) * seconds)
            ship%shield_power(index) = min(ship%desired_shield(index), (CONST_MAX_DAMAGE - ship%shield_damage(index)) / 4)
        end do
    end subroutine advance_interval

    pure subroutine next_repair_boundary(ship, start_time, boundary)
        type(ship_type), intent(in)    :: ship
        integer(i8),     intent(in)    :: start_time
        integer(i8),     intent(inout) :: boundary

        integer(i4) :: index
        integer(i8) :: ticks
        real(wp)    :: seconds

        do index = 1, 2
            if (ship%shield_damage(index) <= 0) cycle
            if (ship%repair_rate(index + 1) <= 0.0_wp) cycle

            seconds = max(0.0_wp, 1.0_wp - ship%repair_credit(index + 1)) / ship%repair_rate(index + 1)
            if (seconds >= real(boundary - start_time, wp) / real(CLOCK_TICKS_PER_SECOND, wp)) cycle

            ticks    = max(1_i8, ceiling(seconds * real(CLOCK_TICKS_PER_SECOND, wp), kind=i8))
            boundary = min(boundary, start_time + ticks)
        end do
    end subroutine next_repair_boundary

    pure subroutine repair_damage(damage, credit, amount)
        integer(i4), intent(inout) :: damage
        real(wp),    intent(inout) :: credit
        real(wp),    intent(in)    :: amount

        integer(i4) :: healed
        real(wp)    :: total

        if (damage <= 0) then
            credit = 0.0_wp
            return
        end if

        total  = credit + amount
        healed = min(damage, int(min(total, real(damage, wp)), i4))
        damage = damage - healed
        credit = total - real(healed, wp)

        if (damage == 0) credit = 0.0_wp
    end subroutine repair_damage
end module combat_resource
