! Author:  Philipp Engel
! Licence: ISC
module combat_gorn
    use :: combat_clock, only: CLOCK_TICKS_PER_SECOND
    use :: combat_const
    use :: combat_kind
    use :: combat_prng,  only: prng_real
    use :: combat_type,  only: gorn_type, world_type
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: GORN_OK    = 0
    integer(i4), parameter, public :: GORN_ERROR = 1

    integer(i4), parameter, public :: GORN_HIT_HISTORY     = 40
    integer(i4), parameter, public :: GORN_RESPAWN_SECONDS = 1200

    ! Private parameters.
    integer(i4), parameter :: ATTACK_FIRST_SECONDS = 30
    integer(i4), parameter :: ATTACK_NEXT_SECONDS  = 45

    real(wp), parameter :: ENTRY_CHANCE_PER_SECOND =   0.0005_wp !! source 10530 checked per update; normalised to 1/s
    real(wp), parameter :: ENTRY_HAZARD            = -log(1.0_wp - ENTRY_CHANCE_PER_SECOND)
    real(wp), parameter :: INWARD_TIME_SCALE       =   1000.0_wp !! radius/speed, source 10500
    real(wp), parameter :: ORBIT_RATE              =   0.0009_wp !! radians/s; source 10480
    real(wp), parameter :: OUTER_RADIUS            = 100000.0_wp !! km; source 10580
    real(wp), parameter :: SHIELD_MAX              =    100.0_wp !! source 10590
    real(wp), parameter :: SHIELD_SECONDS          =      6.0_wp !! seconds per shield point; source 10720
    real(wp), parameter :: TARGET_CLOSE_RADIUS     =  25000.0_wp !! source 10960

    ! Public derived types.
    type, public :: gorn_hit_type
        integer(i4) :: base          = 0_i4
        integer(i4) :: target        = 0_i4
        integer(i4) :: shield        = 0_i4
        integer(i4) :: shield_damage = 0_i4
        integer(i4) :: hull_damage   = 0_i4
        logical     :: lethal        = .false.
    end type gorn_hit_type

    type, public :: gorn_log_type
        type(gorn_hit_type) :: hits(GORN_HIT_HISTORY, CONST_MAX_SHIPS) = gorn_hit_type()
        integer(i4)         :: count(CONST_MAX_SHIPS)                  = 0_i4
        integer(i4)         :: defeated_by(CONST_MAX_SHIPS)            = 0_i4
    end type gorn_log_type

    ! Public procedures.
    public :: gorn_fire
    public :: gorn_init
    public :: gorn_log_add
    public :: gorn_schedule
    public :: gorn_target
    public :: gorn_update

    ! Private procedures.
    private :: arrival_delay
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine gorn_fire(world, base, time, hit, status)
        !! Fire once at an exact deadline; a future world driver must replay all due deadlines.
        type(world_type),    intent(inout) :: world
        integer(i4),         intent(in)    :: base
        integer(i8),         intent(in)    :: time
        type(gorn_hit_type), intent(out)   :: hit
        integer(i4),         intent(out)   :: status

        integer(i4) :: hull_damage, raw, shield, shield_damage, target
        integer(i8) :: repair_at
        real(wp)    :: bearing, difference, distance, vector(2)

        hit    = gorn_hit_type()
        status = GORN_ERROR

        if (.not. world%has_gorns) return
        if (base < 1 .or. base > size(world%gorns)) return

        associate (gorn => world%gorns(base))
            if (gorn%respawn_at >= 0_i8 .or. time /= gorn%attack_at) return
            if (time /= gorn%last_update) return

            gorn%attack_at = -1_i8

            if (time <= huge(0_i8) - ATTACK_NEXT_SECONDS * CLOCK_TICKS_PER_SECOND) then
                gorn%attack_at = time + ATTACK_NEXT_SECONDS * CLOCK_TICKS_PER_SECOND
            end if

            status = GORN_OK
            target = gorn_target(world, base)

            if (target == 0) return

            associate (ship => world%ships(target))
                vector   = gorn%position - ship%motion%position
                distance = norm2(vector)
                bearing  = 0.0_wp

                if (distance > 0.0_wp) bearing = atan2(vector(2), vector(1))
                difference = modulo(bearing - ship%motion%heading + CONST_PI, CONST_TAU) - CONST_PI

                shield = 2
                if (abs(difference) <= CONST_PI / 6.0_wp) shield = 1

                raw = int(min(real(huge(0), wp) / 2.0_wp, 10.0_wp + 45000.0_wp * real(30 - ship%shield_power(shield), wp) / (distance + 1.0_wp)), i4)

                hull_damage   = min(raw / 2, CONST_MAX_DAMAGE - ship%damage)
                shield_damage = raw

                if (shield == 1) shield_damage = raw / 2
                shield_damage = min(shield_damage, CONST_MAX_DAMAGE - ship%shield_damage(shield))

                ship%damage                = ship%damage + hull_damage
                ship%shield_damage(shield) = ship%shield_damage(shield) + shield_damage
                ship%shield_power(shield)  = min(ship%shield_power(shield), (CONST_MAX_DAMAGE - ship%shield_damage(shield)) / 4)
                ship%repair_credit         = 0.0_wp

                repair_at = huge(0_i8)

                if (time <= huge(0_i8) - CONST_REPAIR_DELAY * CLOCK_TICKS_PER_SECOND) then
                    repair_at = time + CONST_REPAIR_DELAY * CLOCK_TICKS_PER_SECOND
                end if

                ship%repair_until        = max(ship%repair_until, repair_at)
                ship%last_attacker       = 0_i4
                ship%last_attacker_owner = 0_i4

                hit = gorn_hit_type(base, target, shield, shield_damage, hull_damage, .false.)
                if (ship%damage < CONST_MAX_DAMAGE) return

                hit%lethal  = .true.
                ship%active = .false.

                if (gorn%kills < huge(0_i4)) gorn%kills = gorn%kills + 1
            end associate
        end associate
    end subroutine gorn_fire

    subroutine gorn_init(world, time, status)
        type(world_type), intent(inout) :: world
        integer(i8),      intent(in)    :: time
        integer(i4),      intent(out)   :: status

        integer(i4) :: i
        integer(i8) :: delay
        real(wp)    :: angle

        status = GORN_ERROR
        if (time < 0_i8 .or. world%has_gorns) return

        do i = 1, size(world%gorns)
            associate (gorn => world%gorns(i))
                angle = modulo(real(i, wp) * CONST_PI / 2.0_wp, CONST_TAU)
                gorn  = gorn_type(last_update=time, angle=angle, radius=OUTER_RADIUS, shield=SHIELD_MAX)

                gorn%attack_at = -1_i8

                if (time <= huge(0_i8) - ATTACK_FIRST_SECONDS * CLOCK_TICKS_PER_SECOND) then
                    gorn%attack_at = time + ATTACK_FIRST_SECONDS * CLOCK_TICKS_PER_SECOND
                end if

                delay = arrival_delay()
                if (delay <= huge(time) - time) gorn%arrival_at = time + delay

                gorn%position = OUTER_RADIUS *              [  cos(angle), sin(angle) ]
                gorn%velocity = OUTER_RADIUS * ORBIT_RATE * [ -sin(angle), cos(angle) ]
            end associate
        end do

        world%has_gorns = .true.
        status = GORN_OK
    end subroutine gorn_init

    pure subroutine gorn_log_add(log, hit)
        type(gorn_log_type), intent(inout) :: log
        type(gorn_hit_type), intent(in)    :: hit

        integer(i4) :: count, target

        target = hit%target
        if (target < 1 .or. target > size(log%count)) return

        count = log%count(target)

        if (count == GORN_HIT_HISTORY) then
            log%hits(1:GORN_HIT_HISTORY - 1, target) = log%hits(2:GORN_HIT_HISTORY, target)
        else
            count = count + 1
            log%count(target) = count
        end if

        log%hits(count, target) = hit
        if (hit%lethal) log%defeated_by(target) = hit%base
    end subroutine gorn_log_add

    subroutine gorn_schedule(world, base, status)
        !! Sample the next inward journey after a destroyed base’s respawn.
        type(world_type), intent(inout) :: world
        integer(i4),      intent(in)    :: base
        integer(i4),      intent(out)   :: status

        integer(i8) :: delay

        status = GORN_ERROR
        if (base < 1 .or. base > size(world%gorns)) return

        associate (gorn => world%gorns(base))
            if (gorn%respawn_at < 0_i8) return
            delay = arrival_delay()

            gorn%arrival_at = huge(0_i8)

            if (delay <= huge(0_i8) - gorn%respawn_at) then
                gorn%arrival_at = gorn%respawn_at + delay
            end if
        end associate

        status = GORN_OK
    end subroutine gorn_schedule

    pure integer(i4) function gorn_target(world, base) result(ship)
        !! Nearby ships take priority; otherwise a ship outside the combat zone is eligible.
        type(world_type), intent(in) :: world
        integer(i4),      intent(in) :: base

        integer(i4) :: i
        real(wp)    :: distance, nearest

        ship = 0_i4
        if (base < 1 .or. base > size(world%gorns)) return

        nearest = huge(1.0_wp)

        do i = 1, size(world%ships)
            if (.not. world%ships(i)%active) cycle

            distance = norm2(world%gorns(base)%position - world%ships(i)%motion%position)

            if (distance > TARGET_CLOSE_RADIUS .and. norm2(world%ships(i)%motion%position) < CONST_GORN_COMBAT_RADIUS) cycle
            if (distance >= nearest) cycle

            nearest = distance

            ship = i
        end do
    end function gorn_target

    pure subroutine gorn_update(world, time, status)
        type(world_type), intent(inout) :: world
        integer(i8),      intent(in)    :: time
        integer(i4),      intent(out)   :: status

        integer(i4)     :: i
        integer(i8)     :: start
        real(wp)        :: radial_seconds, radial_speed, seconds
        type(gorn_type) :: nexts(size(world%gorns))

        status = GORN_ERROR

        if (time < 0_i8) return

        if (.not. world%has_gorns) then
            status = GORN_OK
            return
        end if

        if (any(world%gorns%last_update > time)) return

        nexts = world%gorns

        do i = 1, size(nexts)
            associate (next => nexts(i))
                start = next%last_update

                if (next%respawn_at >= 0_i8) then
                    if (time < next%respawn_at) then
                        seconds = real(time - start, wp) / real(CLOCK_TICKS_PER_SECOND, wp)

                        next%angle       = modulo(next%angle + modulo(seconds * ORBIT_RATE, CONST_TAU), CONST_TAU)
                        next%last_update = time

                        cycle
                    end if

                    seconds = real(next%respawn_at - start, wp) / real(CLOCK_TICKS_PER_SECOND, wp)
                    start   = next%respawn_at

                    next%angle      = modulo(next%angle + modulo(seconds * ORBIT_RATE, CONST_TAU), CONST_TAU)
                    next%radius     = OUTER_RADIUS
                    next%shield     = SHIELD_MAX
                    next%kills      = 0_i4
                    next%inbound    = .false.
                    next%in_zone    = .false.
                    next%respawn_at = -1_i8
                    next%attack_at  = -1_i8

                    if (start <= huge(0_i8) - ATTACK_FIRST_SECONDS * CLOCK_TICKS_PER_SECOND) then
                        next%attack_at = start + ATTACK_FIRST_SECONDS * CLOCK_TICKS_PER_SECOND
                    end if
                end if

                seconds = real(time - start, wp) / real(CLOCK_TICKS_PER_SECOND, wp)

                next%angle  = modulo(next%angle + modulo(seconds * ORBIT_RATE, CONST_TAU), CONST_TAU)
                next%shield = min(SHIELD_MAX, next%shield + seconds / SHIELD_SECONDS)

                radial_seconds = 0.0_wp

                if (next%inbound) then
                    radial_seconds = seconds
                else if (next%arrival_at >= 0_i8 .and. time >= next%arrival_at) then
                    next%inbound = .true.

                    radial_seconds = real(time - next%arrival_at, wp) / real(CLOCK_TICKS_PER_SECOND, wp)
                end if

                if (radial_seconds > 0.0_wp) next%radius = next%radius * exp(-radial_seconds / INWARD_TIME_SCALE)

                if (next%radius <= CONST_GORN_COMBAT_RADIUS .and. .not. next%in_zone) then
                    next%in_zone = .true.
                    if (next%zone_entries < huge(0_i8)) next%zone_entries = next%zone_entries + 1_i8
                end if

                radial_speed = 0.0_wp
                if (next%inbound) radial_speed = next%radius / INWARD_TIME_SCALE

                next%position    = next%radius * [ cos(next%angle), sin(next%angle) ]
                next%velocity    = -radial_speed * [ cos(next%angle), sin(next%angle) ] + next%radius * ORBIT_RATE * [ -sin(next%angle), cos(next%angle) ]
                next%last_update = time
            end associate
        end do

        world%gorns = nexts

        status = GORN_OK
    end subroutine gorn_update

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    integer(i8) function arrival_delay() result(delay)
        real(wp) :: draw, ticks

        draw  = prng_real()
        ticks = -log(1.0_wp - draw) / ENTRY_HAZARD * real(CLOCK_TICKS_PER_SECOND, wp)
        delay = huge(0_i8)

        if (ticks < real(huge(0_i8), wp)) delay = max(1_i8, ceiling(ticks, kind=i8))
    end function arrival_delay
end module combat_gorn
