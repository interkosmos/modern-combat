! Author:  Philipp Engel
! Licence: ISC
module combat_const
    use :: combat_kind
    implicit none (type, external)
    private

    character(*), parameter, public :: CONST_VERSION = '1.0.0'

    character(*), parameter, public :: CONST_DEFAULT_ADDRESS = '127.0.0.1'
    integer(i4),  parameter, public :: CONST_DEFAULT_PORT    = 4000

    real(wp), parameter, public :: CONST_PI  = acos(-1.0_wp)
    real(wp), parameter, public :: CONST_TAU = 2.0_wp * CONST_PI

    ! Ship, resource and command rules of the original version.
    integer(i4), parameter, public :: CONST_COMMAND_LEN         =    70
    integer(i4), parameter, public :: CONST_DAYFILE_ENTRIES     =    30
    integer(i4), parameter, public :: CONST_ENGINE_FAILURE_HEAT =  8000
    integer(i4), parameter, public :: CONST_ENGINE_INJURY       =    10
    integer(i4), parameter, public :: CONST_ENGINE_REPAIR_HEAT  =  1000
    integer(i4), parameter, public :: CONST_ENGINE_RESET_HEAT   =  7999
    integer(i4), parameter, public :: CONST_GORN_BASES          =     4
    integer(i4), parameter, public :: CONST_GORN_SHIP_OFFSET    =    20
    integer(i4), parameter, public :: CONST_INITIAL_ENERGY      = 35000
    integer(i4), parameter, public :: CONST_INITIAL_MISSILES    =    25
    integer(i4), parameter, public :: CONST_MAX_DAMAGE          =   100
    integer(i4), parameter, public :: CONST_MAX_SHIELD_POWER    =    25
    integer(i4), parameter, public :: CONST_MAX_SHIPS           =    15
    integer(i4), parameter, public :: CONST_MAX_THRUST_SECONDS  =   300
    integer(i4), parameter, public :: CONST_NAME_LEN            =    20
    integer(i4), parameter, public :: CONST_REPAIR_DELAY        =    40
    integer(i4), parameter, public :: CONST_SENSOR_RANGE        = 30000

    real(wp), parameter, public :: CONST_ENGINE_REPAIR_ODDS  =     0.1_wp
    real(wp), parameter, public :: CONST_GORN_COMBAT_RADIUS  = 70000.0_wp
    real(wp), parameter, public :: CONST_INITIAL_REPAIR_RATE =     0.5_wp
    real(wp), parameter, public :: CONST_MAX_ACCELERATION    =     5.0_wp
    real(wp), parameter, public :: CONST_MAX_TURN_DEGREES    =   360.0_wp
    real(wp), parameter, public :: CONST_MAX_TURN_RATE       =     6.0_wp
    real(wp), parameter, public :: CONST_REPAIR_RATE_TOTAL   =     1.5_wp
    real(wp), parameter, public :: CONST_SPAWN_RADIUS        = 10000.0_wp
    real(wp), parameter, public :: CONST_SPAWN_WIDTH         = 30000.0_wp
    real(wp), parameter, public :: CONST_STOP_RANGE          = 30000.0_wp
end module combat_const
