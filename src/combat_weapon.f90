! Author:  Philipp Engel
! Licence: ISC
module combat_weapon
    use :: combat_clock
    use :: combat_const
    use :: combat_geometry
    use :: combat_gorn, only: GORN_RESPAWN_SECONDS
    use :: combat_kind
    use :: combat_type, only: world_type
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: WEAPON_OK    = 0
    integer(i4), parameter, public :: WEAPON_ERROR = 1

    integer(i4), parameter, public :: WEAPON_LASER   = 1
    integer(i4), parameter, public :: WEAPON_MISSILE = 2

    integer(i4), parameter, public :: WEAPON_MAX_BEAM = 2000

    ! Private parameters.
    integer(i4), parameter :: GORN_KILL_ENERGY_BASE  = 30000
    integer(i4), parameter :: GORN_KILL_ENERGY_EACH  = 10000
    integer(i4), parameter :: KILL_ENERGY_BONUS      = 5000
    integer(i4), parameter :: LASER_COOLDOWN_BASE    = 10
    integer(i4), parameter :: LASER_COOLDOWN_DIVISOR = 40
    integer(i4), parameter :: LASER_DAMAGE_FACTOR    = 12
    integer(i4), parameter :: LASER_MAX_COOLDOWN     = WEAPON_MAX_BEAM / LASER_COOLDOWN_DIVISOR + LASER_COOLDOWN_BASE
    integer(i4), parameter :: LASER_SHIELD_BASE      = 33
    integer(i4), parameter :: MAX_HITS               = 3 * (CONST_MAX_SHIPS - 1 + CONST_GORN_BASES)
    integer(i4), parameter :: MISSILE_COOLDOWN       = 60
    integer(i4), parameter :: MISSILE_DAMAGE_BASE    = 102
    integer(i4), parameter :: MISSILE_SHIELD_FACTOR  = 4
    integer(i4), parameter :: RELOAD_KILLS           = 5

    real(wp), parameter :: MISSILE_RANGE = 20000.0_wp
    real(wp), parameter :: LASER_CONE    = 0.018325783_wp
    real(wp), parameter :: MISSILE_CONE  = 0.087266463_wp

    ! Public derived types.
    type, public :: weapon_hit_type
        integer(i4) :: attacker      = 0
        integer(i4) :: target        = 0
        integer(i4) :: shield        = 0
        integer(i4) :: shield_damage = 0
        integer(i4) :: hull_damage   = 0
        integer(i4) :: kind          = 0
        logical     :: lethal        = .false.
    end type weapon_hit_type

    type, public :: weapon_log_type
        type(weapon_hit_type) :: hits(MAX_HITS) = weapon_hit_type()
        integer(i4)           :: count          = 0
    end type weapon_log_type

    ! Public procedures.
    public :: weapon_depart
    public :: weapon_fire_laser
    public :: weapon_fire_missile

    ! Private procedures.
    private :: apply_gorn_hit
    private :: apply_hit
    private :: gorn_geometry
    private :: shield_side
    private :: target_geometry
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine weapon_depart(world, ship, status)
        !! The original credits the last attacker on a damaged player’s hangup.
        !! Owner identity prevents a recycled slot from receiving an old reward.
        type(world_type), intent(inout) :: world
        integer(i4),      intent(in)    :: ship
        integer(i4),      intent(out)   :: status

        integer(i4) :: attacker

        status = WEAPON_ERROR
        if (ship < 1 .or. ship > size(world%ships)) return

        status = WEAPON_OK
        if (.not. world%ships(ship)%active .or. world%ships(ship)%damage <= 0) return

        attacker = world%ships(ship)%last_attacker
        if (attacker < 1 .or. attacker > size(world%ships)) return

        if (.not. world%ships(attacker)%active) return
        if (world%ships(attacker)%owner_id /= world%ships(ship)%last_attacker_owner) return

        world%ships(attacker)%energy = int(min(real(huge(0_i4), wp), real(world%ships(attacker)%energy, wp) + real(world%ships(ship)%energy, wp)), i4)

        if (world%ships(attacker)%kills < huge(0_i4)) world%ships(attacker)%kills = world%ships(attacker)%kills + 1
        if (mod(world%ships(attacker)%kills, RELOAD_KILLS) == 0) world%ships(attacker)%missiles = CONST_INITIAL_MISSILES
    end subroutine weapon_depart

    pure subroutine weapon_fire_laser(world, attacker, requested, time, log, fired, status)
        type(world_type),      intent(inout) :: world
        integer(i4),           intent(in)    :: attacker
        integer(i4),           intent(in)    :: requested
        integer(i8),           intent(in)    :: time
        type(weapon_log_type), intent(inout) :: log
        logical,               intent(out)   :: fired
        integer(i4),           intent(out)   :: status

        integer(i4) :: base, beam, hit, shield, target
        logical     :: defined
        real(wp)    :: azimuth, distance

        status = WEAPON_ERROR
        fired  = .false.

        if (attacker < 1 .or. attacker > size(world%ships) .or. time < 0_i8) return

        associate (ship => world%ships(attacker))
            if (.not. ship%active) return

            status = WEAPON_OK
            if (requested <= 0 .or. time < ship%cooldown_until(3)) return

            beam = min(WEAPON_MAX_BEAM, requested, ship%energy - 1)
            if (beam <= 0) return

            if (time > huge(time) - LASER_MAX_COOLDOWN * CLOCK_TICKS_PER_SECOND) then
                status = WEAPON_ERROR
                return
            end if

            if (log%count > MAX_HITS - (size(world%ships) - 1 + size(world%gorns))) then
                status = WEAPON_ERROR
                return
            end if

            ship%energy            = ship%energy - beam
            ship%cooldown(3)       = beam / LASER_COOLDOWN_DIVISOR + LASER_COOLDOWN_BASE
            ship%cooldown_until(3) = time + int(ship%cooldown(3), i8) * CLOCK_TICKS_PER_SECOND

            fired = .true.

            do target = 1, size(world%ships)
                associate (target_ship => world%ships(target))
                    if (target == attacker .or. .not. target_ship%active) cycle

                    call target_geometry(world, attacker, target, azimuth, distance, defined)
                    if (.not. defined .or. abs(azimuth) > LASER_CONE) cycle

                    shield = shield_side(world, attacker, target)

                    hit = int(min(real(huge(0_i4), wp) / 2.0_wp, real(beam, wp) * real(LASER_DAMAGE_FACTOR, wp) * real(LASER_SHIELD_BASE - target_ship%shield_power(shield), wp) / (aint(distance) + 1.0_wp)), i4)
                    if (hit <= 0) cycle

                    call apply_hit(world, attacker, target, shield, hit, WEAPON_LASER, time, log)
                end associate
            end do

            if (.not. world%has_gorns) return

            do base = 1, size(world%gorns)
                associate (gorn => world%gorns(base))
                    if (gorn%respawn_at >= 0_i8) cycle

                    call gorn_geometry(world, attacker, base, azimuth, distance, defined)
                    if (.not. defined .or. abs(azimuth) > LASER_CONE) cycle

                    hit = int(min(real(huge(0_i4), wp) / 2.0_wp, real(beam, wp) * 3.0_wp * (125.0_wp - gorn%shield) / (aint(distance) + 1.0_wp)), i4)
                    if (hit <= 0) cycle

                    call apply_gorn_hit(world, attacker, base, hit, WEAPON_LASER, time, log)
                end associate
            end do
        end associate
    end subroutine weapon_fire_laser

    pure subroutine weapon_fire_missile(world, attacker, target, time, log, fired, status)
        type(world_type),      intent(inout) :: world
        integer(i4),           intent(in)    :: attacker
        integer(i4),           intent(in)    :: target
        integer(i8),           intent(in)    :: time
        type(weapon_log_type), intent(inout) :: log
        logical,               intent(out)   :: fired
        integer(i4),           intent(out)   :: status

        integer(i4) :: base, slot, shield, hit
        logical     :: defined
        real(wp)    :: azimuth, distance

        status = WEAPON_ERROR
        fired  = .false.

        if (attacker < 1 .or. attacker > size(world%ships) .or. time < 0_i8) return

        associate (attacker_ship => world%ships(attacker))
            if (.not. attacker_ship%active) return

            status = WEAPON_OK
            if (target == attacker .or. attacker_ship%missiles <= 0) return
            if (target < 1 .or. target > CONST_GORN_SHIP_OFFSET + size(world%gorns)) return

            base = target - CONST_GORN_SHIP_OFFSET

            if (target >= 1 .and. target <= size(world%ships)) then
                if (.not. world%ships(target)%active) return
            else if (base >= 1 .and. base <= size(world%gorns)) then
                if (.not. world%has_gorns .or. world%gorns(base)%respawn_at >= 0_i8) return
            else
                return
            end if

            slot = 0

            if (time >= attacker_ship%cooldown_until(1)) then
                slot = 1
            else if (time >= attacker_ship%cooldown_until(2)) then
                slot = 2
            end if

            if (slot == 0) return

            if (time > huge(time) - MISSILE_COOLDOWN * CLOCK_TICKS_PER_SECOND .or. log%count == MAX_HITS) then
                status = WEAPON_ERROR
                return
            end if

            attacker_ship%missiles             = attacker_ship%missiles - 1
            attacker_ship%cooldown_until(slot) = time + MISSILE_COOLDOWN * CLOCK_TICKS_PER_SECOND
            attacker_ship%cooldown(slot)       = MISSILE_COOLDOWN
        end associate

        fired = .true.

        if (base >= 1 .and. base <= size(world%gorns)) then
            call gorn_geometry(world, attacker, base, azimuth, distance, defined)
            if (.not. defined .or. distance >= MISSILE_RANGE .or. abs(azimuth) > MISSILE_CONE) return

            hit = int((112.0_wp - world%gorns(base)%shield) / 3.0_wp, i4)
            if (hit > 0) call apply_gorn_hit(world, attacker, base, hit, WEAPON_MISSILE, time, log)
        else
            call target_geometry(world, attacker, target, azimuth, distance, defined)
            if (.not. defined .or. distance >= MISSILE_RANGE .or. abs(azimuth) > MISSILE_CONE) return

            shield = shield_side(world, attacker, target)

            hit = MISSILE_DAMAGE_BASE - MISSILE_SHIELD_FACTOR * world%ships(target)%shield_power(shield)
            call apply_hit(world, attacker, target, shield, hit, WEAPON_MISSILE, time, log)
        end if
    end subroutine weapon_fire_missile

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    pure subroutine apply_gorn_hit(world, attacker, base, raw, kind, time, log)
        type(world_type),      intent(inout) :: world
        integer(i4),           intent(in)    :: attacker
        integer(i4),           intent(in)    :: base
        integer(i4),           intent(in)    :: raw
        integer(i4),           intent(in)    :: kind
        integer(i8),           intent(in)    :: time
        type(weapon_log_type), intent(inout) :: log

        integer(i4) :: hit

        associate (gorn => world%gorns(base), ship => world%ships(attacker))
            hit = min(raw, int(gorn%shield, i4))
            if (hit <= 0) return

            gorn%shield = gorn%shield - real(hit, wp)

            log%count           = log%count + 1
            log%hits(log%count) = weapon_hit_type(attacker, CONST_GORN_SHIP_OFFSET + base, 0, hit, 0, kind, .false.)

            if (gorn%shield >= 1.0_wp) return

            log%hits(log%count)%lethal = .true.

            gorn%respawn_at = huge(0_i8)

            if (time <= huge(0_i8) - GORN_RESPAWN_SECONDS * CLOCK_TICKS_PER_SECOND) then
                gorn%respawn_at = time + GORN_RESPAWN_SECONDS * CLOCK_TICKS_PER_SECOND
            end if

            if (ship%kills < huge(0_i4)) ship%kills = ship%kills + 1
            if (mod(ship%kills, RELOAD_KILLS) == 0) ship%missiles = CONST_INITIAL_MISSILES

            ship%damage        = 0
            ship%shield_damage = 0
            ship%shield_power  = min(ship%desired_shield, CONST_MAX_SHIELD_POWER)
            ship%repair_credit = 0.0_wp
            ship%energy        = int(min(real(huge(0_i4), wp), real(ship%energy, wp) + real(GORN_KILL_ENERGY_BASE, wp) + real(GORN_KILL_ENERGY_EACH, wp) * real(gorn%kills, wp)), i4)
        end associate
    end subroutine apply_gorn_hit

    pure subroutine apply_hit(world, attacker, target, shield, raw, kind, time, log)
        type(world_type),      intent(inout) :: world
        integer(i4),           intent(in)    :: attacker
        integer(i4),           intent(in)    :: target
        integer(i4),           intent(in)    :: shield
        integer(i4),           intent(in)    :: raw
        integer(i4),           intent(in)    :: kind
        integer(i8),           intent(in)    :: time
        type(weapon_log_type), intent(inout) :: log

        integer(i4) :: hull_hit, shield_hit

        associate (attacker_ship => world%ships(attacker), target_ship => world%ships(target))
            hull_hit = min(raw / 2, CONST_MAX_DAMAGE - target_ship%damage)

            shield_hit = raw
            if (shield == 1) shield_hit = raw / 2

            shield_hit = min(shield_hit, CONST_MAX_DAMAGE - target_ship%shield_damage(shield))

            target_ship%damage                = target_ship%damage + hull_hit
            target_ship%shield_damage(shield) = target_ship%shield_damage(shield) + shield_hit
            target_ship%shield_power(shield)  = min(target_ship%shield_power(shield), (CONST_MAX_DAMAGE - target_ship%shield_damage(shield)) / 4)
            target_ship%repair_credit         = 0.0_wp
            target_ship%repair_until          = max(target_ship%repair_until, time + CONST_REPAIR_DELAY * CLOCK_TICKS_PER_SECOND)
            target_ship%last_attacker         = attacker
            target_ship%last_attacker_owner   = attacker_ship%owner_id

            log%count           = log%count + 1
            log%hits(log%count) = weapon_hit_type(attacker, target, shield, shield_hit, hull_hit, kind, .false.)

            if (target_ship%damage < CONST_MAX_DAMAGE) return

            log%hits(log%count)%lethal = .true.
            target_ship%active = .false.

            if (attacker_ship%kills < huge(0_i4)) attacker_ship%kills = attacker_ship%kills + 1
            if (mod(attacker_ship%kills, RELOAD_KILLS) == 0) attacker_ship%missiles = CONST_INITIAL_MISSILES

            attacker_ship%energy = int(min(real(huge(0_i4), wp), real(attacker_ship%energy, wp) + real(target_ship%energy, wp) + real(KILL_ENERGY_BONUS, wp)), i4)
        end associate
    end subroutine apply_hit

    pure subroutine gorn_geometry(world, attacker, base, azimuth, distance, defined)
        type(world_type), intent(in)  :: world
        integer(i4),      intent(in)  :: attacker
        integer(i4),      intent(in)  :: base
        real(wp),         intent(out) :: azimuth
        real(wp),         intent(out) :: distance
        logical,          intent(out) :: defined

        real(wp) :: bearing, vector(2)

        associate (gorn => world%gorns(base), attacker_ship => world%ships(attacker))
            vector   = gorn%position - attacker_ship%motion%position
            distance = geometry_distance(attacker_ship%motion%position, gorn%position)

            call geometry_bearing(vector, bearing, defined)

            if (.not. defined .and. distance <= tiny(1.0_wp)) then
                bearing = 0.0_wp
                defined = .true.
            end if

            azimuth = 0.0_wp
            if (defined) azimuth = modulo(bearing - attacker_ship%motion%heading + CONST_PI, 2.0_wp * CONST_PI) - CONST_PI
        end associate
    end subroutine gorn_geometry

    pure integer(i4) function shield_side(world, attacker, target) result(side)
        type(world_type), intent(in) :: world
        integer(i4),      intent(in) :: attacker
        integer(i4),      intent(in) :: target

        logical  :: defined
        real(wp) :: bearing, difference, vector(2)

        associate (attacker_ship => world%ships(attacker), target_ship => world%ships(target))
            vector = attacker_ship%motion%position - target_ship%motion%position
            call geometry_bearing(vector, bearing, defined)

            side = 2
            if (.not. defined) return

            difference = modulo(bearing - target_ship%motion%heading + CONST_PI, 2.0_wp * CONST_PI) - CONST_PI
            if (abs(difference) <= CONST_PI / 6.0_wp) side = 1
        end associate
    end function shield_side

    pure subroutine target_geometry(world, attacker, target, azimuth, distance, defined)
        type(world_type), intent(in)  :: world
        integer(i4),      intent(in)  :: attacker
        integer(i4),      intent(in)  :: target
        real(wp),         intent(out) :: azimuth
        real(wp),         intent(out) :: distance
        logical,          intent(out) :: defined

        real(wp) :: bearing, vector(2)

        associate (attacker_ship => world%ships(attacker), target_ship => world%ships(target))
            vector   = target_ship%motion%position - attacker_ship%motion%position
            distance = geometry_distance(attacker_ship%motion%position, target_ship%motion%position)

            call geometry_bearing(vector, bearing, defined)

            azimuth = 0.0_wp

            if (.not. defined .and. distance <= tiny(1.0_wp)) then
                defined = .true.
                return
            end if

            if (.not. defined) return

            azimuth = modulo(bearing - attacker_ship%motion%heading + CONST_PI, 2.0_wp * CONST_PI) - CONST_PI
        end associate
    end subroutine target_geometry
end module combat_weapon
