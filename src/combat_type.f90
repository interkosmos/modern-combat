! Author:  Philipp Engel
! Licence: ISC
module combat_type
    use :: combat_const
    use :: combat_kind
    implicit none (type, external)
    private

    type, public :: dayfile_entry_type
        character(CONST_NAME_LEN) :: name         = ' '
        character(10)             :: time_on      = ' '
        character(10)             :: time_off     = ' '
        character(3)              :: state        = ' '
        character(7)              :: user         = ' '
        integer(i4)               :: ship         = 0_i4
        integer(i4)               :: kills        = 0_i4
        integer(i4)               :: terminal     = 0_i4
        logical                   :: pending_time = .false.
    end type dayfile_entry_type

    type, public :: gorn_type
        integer(i8) :: last_update  =  0_i8
        integer(i8) :: arrival_at   = -1_i8
        integer(i8) :: attack_at    = -1_i8
        integer(i8) :: respawn_at   = -1_i8
        integer(i4) :: kills        =  0_i4
        integer(i8) :: zone_entries =  0_i8
        logical     :: inbound      = .false.
        logical     :: in_zone      = .false.
        real(wp)    :: angle        =   0.0_wp
        real(wp)    :: radius       =   0.0_wp
        real(wp)    :: shield       = 100.0_wp
        real(wp)    :: position(2)  =   0.0_wp
        real(wp)    :: velocity(2)  =   0.0_wp
    end type gorn_type

    type, public :: motion_type
        integer(i8) :: last_update  = 0_i8   !! non-negative microseconds
        integer(i8) :: thrust_until = 0_i8   !! non-negative microseconds
        integer(i8) :: turn_until   = 0_i8   !! non-negative microseconds
        real(wp)    :: acceleration = 0.0_wp !! signed units/s^2 along heading
        real(wp)    :: angular_rate = 0.0_wp !! radians/s
        real(wp)    :: heading      = 0.0_wp !! radians counter-clockwise from +x
        real(wp)    :: position(2)  = 0.0_wp !! distance units
        real(wp)    :: velocity(2)  = 0.0_wp !! units/s
    end type motion_type

    type, public :: ship_type
        type(motion_type)         :: motion              = motion_type()
        character(CONST_NAME_LEN) :: name                = ' '
        integer(i4)               :: owner_id            = 0_i4
        integer(i4)               :: sensor_range        = CONST_SENSOR_RANGE
        integer(i4)               :: tracking            = 0_i4
        integer(i4)               :: dayfile_slot        = 0_i4
        logical                   :: active              = .false.
        logical                   :: headers             = .false.
        integer(i4)               :: cooldown(3)         = 0_i4
        integer(i8)               :: cooldown_until(3)   = 0_i8
        integer(i4)               :: last_attacker       = 0_i4
        integer(i4)               :: last_attacker_owner = 0_i4
        integer(i4)               :: damage              = 0_i4
        integer(i4)               :: energy              = CONST_INITIAL_ENERGY
        integer(i4)               :: heat                = 0_i4
        logical                   :: engine_failed       = .false.
        logical                   :: engine_notice       = .false.
        integer(i4)               :: kills               = 0_i4
        integer(i4)               :: missiles            = CONST_INITIAL_MISSILES
        integer(i4)               :: shield_damage(2)    = 0_i4
        integer(i4)               :: shield_power(2)     = CONST_MAX_SHIELD_POWER
        integer(i4)               :: desired_shield(2)   = CONST_MAX_SHIELD_POWER
        integer(i8)               :: repair_until        = 0_i8
        real(wp)                  :: repair_rate(3)      = CONST_INITIAL_REPAIR_RATE
        real(wp)                  :: repair_credit(3)    = 0.0_wp
        real(wp)                  :: energy_fraction     = 0.0_wp
        real(wp)                  :: heat_fraction       = 0.0_wp
    end type ship_type

    type, public :: world_type
        integer(i4)              :: dayfile_head                   = 0_i4
        logical                  :: has_gorns                      = .false.
        type(dayfile_entry_type) :: dayfile(CONST_DAYFILE_ENTRIES) = dayfile_entry_type()
        type(gorn_type)          :: gorns(CONST_GORN_BASES)        = gorn_type()
        type(ship_type)          :: ships(CONST_MAX_SHIPS)         = ship_type()
    end type world_type
end module combat_type
