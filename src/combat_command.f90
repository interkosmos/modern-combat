! Author:  Philipp Engel
! Licence: ISC
module combat_command
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: combat_clock,  only: CLOCK_TICKS_PER_SECOND
    use :: combat_const
    use :: combat_gorn
    use :: combat_kind
    use :: combat_prng,   only: prng_real
    use :: combat_resource
    use :: combat_report
    use :: combat_string, only: string_uppercase
    use :: combat_type,   only: world_type
    use :: combat_weapon
    use :: combat_world
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: COMMAND_DEPART_NONE   = 0
    integer(i4), parameter, public :: COMMAND_DEPART_POWER  = 1
    integer(i4), parameter, public :: COMMAND_DEPART_SELF   = 2
    integer(i4), parameter, public :: COMMAND_ERROR         = 3
    integer(i4), parameter, public :: COMMAND_INVALID       = 1
    integer(i4), parameter, public :: COMMAND_OK            = 0
    integer(i4), parameter, public :: COMMAND_UNIMPLEMENTED = 2

    ! Private parameters.
    integer(i4), parameter :: MAX_WEAPON_ACTIONS = 3

    ! Private derived types.
    type :: instruction_type
        character   :: letter      = 'N'
        real(wp)    :: argument(2) = 0.0_wp
        integer(i4) :: count       = 0_i4
    end type instruction_type

    public :: command_execute

    private :: execute
    private :: integer_argument
    private :: parse
    private :: skip_spaces
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine command_execute(world, ship, line, time, report, depart, status, hits, gorn_hits, departure_reason)
        type(world_type),     intent(inout)         :: world
        integer(i4),           intent(in)            :: ship
        character(*),          intent(in)            :: line
        integer(i8),           intent(in)            :: time
        type(report_type),     intent(out)           :: report
        logical,               intent(out)           :: depart
        integer(i4),           intent(out)           :: status
        type(weapon_log_type), intent(out), optional :: hits
        type(gorn_log_type),   intent(out), optional :: gorn_hits
        integer(i4),           intent(out), optional :: departure_reason

        character(3)                 :: state
        character(CONST_COMMAND_LEN) :: text
        integer(i4)                  :: count, i, rc, weapon_count
        logical                      :: informed, refresh
        type(gorn_log_type)          :: attack_log
        type(instruction_type)       :: instructions(CONST_COMMAND_LEN)
        type(world_type)             :: next
        type(weapon_log_type)        :: shot_log

        report = report_type()
        depart = .false.
        status = COMMAND_INVALID

        if (present(departure_reason)) departure_reason = COMMAND_DEPART_NONE

        shot_log   = weapon_log_type()
        attack_log = gorn_log_type()

        if (present(hits)) hits = shot_log
        if (present(gorn_hits)) gorn_hits = attack_log

        if (len_trim(line) > len(text)) return
        if (ship < 1 .or. ship > size(world%ships)) return
        if (.not. world%ships(ship)%active) return

        text = string_uppercase(adjustl(line))

        if (trim(text) /= 'STOP') then
            call parse(trim(text), instructions, count, status)
            if (status /= COMMAND_OK) return
        end if

        next = world

        call world_update(next, time, rc, attack_log)

        status = COMMAND_ERROR
        if (rc /= WORLD_OK) return

        call world_dayfile_defeats(next, attack_log)

        associate (next_ship => next%ships(ship))
            if (.not. next_ship%active) then
                depart = .true.
                world  = next

                if (present(gorn_hits)) gorn_hits = attack_log

                status = COMMAND_OK
                return
            end if

            if (next_ship%engine_notice) then
                call report_add(report, '*BANG* SHIPS ENGINE JUST BLEW UP - IMPULSE POWER ONLY.')
                next_ship%engine_notice = .false.
            end if

            if (next_ship%energy <= 0) then
                call report_add(report, 'POWER LEVEL AT ZERO. ABANDON SHIP.')

                next_ship%active = .false.
                call world_dayfile_depart(next, ship, 'LPR')

                depart = .true.
                world  = next

                if (present(departure_reason)) departure_reason = COMMAND_DEPART_POWER
                if (present(gorn_hits)) gorn_hits = attack_log

                status = COMMAND_OK
                return
            end if

            if (trim(text) == 'STOP') then
                call report_add(report, 'DESTRUCT ORDER VERIFIED.')

                depart = .true.

                do i = 1, size(next%ships)
                    if (i == ship .or. .not. next%ships(i)%active) cycle

                    if (norm2(next%ships(i)%motion%position - next_ship%motion%position) < CONST_STOP_RANGE) then
                        depart = .false.
                    end if
                end do

                if (next%has_gorns) then
                    do i = 1, size(next%gorns)
                        associate (gorn => next%gorns(i))
                            if (gorn%respawn_at >= 0_i8) cycle
                            if (norm2(gorn%position - next_ship%motion%position) < CONST_STOP_RANGE) depart = .false.
                        end associate
                    end do
                end if

                if (depart) then
                    call report_add(report, '-=) SELF-DESTRUCT (=-')
                    call report_add(report, '     ***BOOM***')

                    next_ship%active = .false.

                    call world_dayfile_depart(next, ship, 'DDS')
                    if (present(departure_reason)) departure_reason = COMMAND_DEPART_SELF
                else
                    call report_add(report, 'DESTRUCT ABORT - OBJECT WITHIN 30,000 KM.')
                    call report_status(next, ship, report)
                end if
            else
                refresh  = .false.
                informed = .false.

                weapon_count = 0

                do i = 1, count
                    call execute(next, ship, instructions(i), time, report, shot_log, refresh, informed, weapon_count, status)

                    if (status /= COMMAND_OK) then
                        report = report_type()
                        return
                    end if
                end do

                call report_weapon_hits(next, shot_log, ship, report)

                if (refresh) then
                    if (.not. report_tracking_valid(next, ship)) next_ship%tracking = 0
                    call report_status(next, ship, report)
                end if
            end if

            status = COMMAND_ERROR

            if (report%overflow) then
                report = report_type()
                depart = .false.
                status = COMMAND_INVALID
                return
            end if

            if (.not. depart            .and. &
                next_ship%engine_failed .and. &
                next_ship%damage == 0   .and. &
                next_ship%heat < CONST_ENGINE_REPAIR_HEAT) then

                if (prng_real() > 1.0_wp - CONST_ENGINE_REPAIR_ODDS) then
                    next_ship%engine_failed = .false.
                    call report_add(report, 'ENGINE IS REPAIRED')
                end if
            end if

            if (report%overflow) then
                report = report_type()
                depart = .false.
                status = COMMAND_INVALID
                return
            end if

            do i = 1, shot_log%count
                associate (hit => shot_log%hits(i))
                    if (.not. hit%lethal) cycle

                    if (hit%target <= CONST_GORN_SHIP_OFFSET) then
                        if (hit%attacker < 10) then
                            write (state, '("DD", i1)') hit%attacker
                        else
                            write (state, '("D", i2)') hit%attacker
                        end if

                        call world_dayfile_depart(next, hit%target, state)
                    else
                        call world_dayfile_gorn(next, hit%target - CONST_GORN_SHIP_OFFSET, hit%attacker)

                        call gorn_schedule(next, hit%target - CONST_GORN_SHIP_OFFSET, rc)
                        if (rc /= GORN_OK) return
                    end if
                end associate
            end do
        end associate

        world = next

        if (present(hits)) hits = shot_log
        if (present(gorn_hits)) gorn_hits = attack_log

        status = COMMAND_OK
    end subroutine command_execute

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    subroutine execute(world, ship, instruction, time, report, shot_log, refresh, informed, weapon_count, status)
        type(world_type),       intent(inout) :: world
        integer(i4),            intent(in)    :: ship
        type(instruction_type), intent(in)    :: instruction
        integer(i8),            intent(in)    :: time
        type(report_type),      intent(inout) :: report
        type(weapon_log_type),  intent(inout) :: shot_log
        logical,                intent(inout) :: refresh
        logical,                intent(inout) :: informed
        integer(i4),            intent(inout) :: weapon_count
        integer(i4),            intent(out)   :: status

        integer(i4) :: mode, rc, target
        integer(i8) :: ticks
        logical     :: fired
        real(wp)    :: angle, rate, seconds

        status = COMMAND_INVALID

        select case (instruction%letter)
            case ('A')
                if (world%ships(ship)%engine_failed .and. abs(instruction%argument(1)) > 0.0_wp) then
                    call report_add(report, 'IMPULSE POWER ONLY (.5 MAX)')
                    status = COMMAND_OK
                    return
                end if

                seconds = aint(max(0.0_wp, min(real(CONST_MAX_THRUST_SECONDS, wp), instruction%argument(2))))
                ticks   = int(seconds, i8) * CLOCK_TICKS_PER_SECOND

                if (ticks > huge(time) - time) return

                world%ships(ship)%motion%acceleration = max(-CONST_MAX_ACCELERATION, min(CONST_MAX_ACCELERATION, instruction%argument(1)))
                if (ticks == 0_i8) world%ships(ship)%motion%acceleration = 0.0_wp

                world%ships(ship)%motion%thrust_until = time + ticks
                refresh = .true.

            case ('B')
                world%ships(ship)%headers = (.not. world%ships(ship)%headers)

            case ('F')
                world%ships(ship)%desired_shield = CONST_MAX_SHIELD_POWER
                world%ships(ship)%shield_power   = min(CONST_MAX_SHIELD_POWER, (CONST_MAX_DAMAGE - world%ships(ship)%shield_damage) / 4)
                refresh = .true.

            case ('G')
                if (.not. integer_argument(instruction%argument(1))) return
                world%ships(ship)%sensor_range = int(instruction%argument(1), i4)

            case ('H')
                if (.not. informed) call report_help(report)
                informed = .true.

            case ('I')
                if (.not. integer_argument(instruction%argument(1))) return
                if (.not. integer_argument(instruction%argument(2))) return

                mode   = int(instruction%argument(1), i4)
                target = int(instruction%argument(2), i4)

                if (mode < 1 .or. mode > 6) then
                    status = COMMAND_UNIMPLEMENTED
                    return
                end if

                if (.not. informed) call report_intelligence(world, ship, mode, target, report)
                informed = .true.

            case ('L')
                if (instruction%argument(1) < 1.0_wp) then
                    status = COMMAND_OK
                    return
                end if

                if (weapon_count >= MAX_WEAPON_ACTIONS) return
                weapon_count = weapon_count + 1

                mode = int(min(real(WEAPON_MAX_BEAM, wp), instruction%argument(1)), i4)
                call weapon_fire_laser(world, ship, mode, time, shot_log, fired, rc)
                if (rc /= WEAPON_OK) return
                if (fired) refresh = .true.

            case ('M')
                if (weapon_count >= MAX_WEAPON_ACTIONS) return

                if (.not. integer_argument(instruction%argument(1))) return
                if (.not. integer_argument(instruction%argument(2))) return

                if (world%ships(ship)%missiles <= 0) then
                    call report_add(report, 'MISSILES EXHAUSTED')
                else
                    do mode = 1, 2
                        target = int(instruction%argument(mode), i4)

                        if (target == 0) cycle
                        if (weapon_count >= MAX_WEAPON_ACTIONS) return

                        weapon_count = weapon_count + 1

                        call weapon_fire_missile(world, ship, target, time, shot_log, fired, rc)
                        if (rc /= WEAPON_OK) return
                        if (fired) refresh = .true.
                    end do
                end if

            case ('N')
                refresh = .true.

            case ('P')
                call resource_set_repair(world%ships(ship), instruction%argument(1), instruction%argument(2), rc)
                if (rc /= RESOURCE_OK) return
                refresh = .true.

            case ('R')
                angle = max(-CONST_MAX_TURN_DEGREES, min(CONST_MAX_TURN_DEGREES, instruction%argument(1)))
                rate  = instruction%argument(2)

                if (rate <= 0.0_wp) rate = CONST_MAX_TURN_RATE
                rate = min(rate, CONST_MAX_TURN_RATE)

                ! Check before division/conversion: tiny positive rates can exceed the clock domain.
                seconds = real(huge(time) - time, wp) / real(CLOCK_TICKS_PER_SECOND, wp)
                if (abs(angle) >= rate * seconds .and. abs(angle) > 0.0_wp) return

                seconds = abs(angle) / rate
                if (seconds * real(CLOCK_TICKS_PER_SECOND, wp) >= real(huge(time) - time, wp)) return

                ticks = nint(seconds * real(CLOCK_TICKS_PER_SECOND, wp), i8)
                if (ticks > huge(time) - time) return

                world%ships(ship)%motion%angular_rate = sign(rate, angle) * CONST_PI / 180.0_wp
                if (ticks == 0_i8) world%ships(ship)%motion%angular_rate = 0.0_wp

                world%ships(ship)%motion%turn_until = time + ticks
                refresh = .true.

            case ('S')
                if (.not. integer_argument(instruction%argument(1))) return
                if (.not. integer_argument(instruction%argument(2))) return

                target = max(1_i4, min( 2_i4, int(instruction%argument(1), i4)))
                mode   = max(0_i4, min(25_i4, int(instruction%argument(2), i4)))

                call resource_set_shield(world%ships(ship), target, mode, rc)
                if (rc /= RESOURCE_OK) return
                refresh = .true.

            case ('V')
                if (.not. integer_argument(instruction%argument(1))) return
                target = int(instruction%argument(1), i4)

                if (target == 0) then
                    world%ships(ship)%tracking = 0
                else if (target >= 1 .and. target <= size(world%ships)) then
                    if (target == ship .or. .not. world%ships(target)%active .or. &
                        world%ships(target)%damage >= CONST_MAX_DAMAGE) then
                        status = COMMAND_OK
                        return
                    end if

                    world%ships(ship)%tracking = target
                else if (target > CONST_GORN_SHIP_OFFSET .and. target <= CONST_GORN_SHIP_OFFSET + size(world%gorns)) then
                    if (.not. world%has_gorns) then
                        status = COMMAND_OK
                        return
                    end if

                    if (world%gorns(target - CONST_GORN_SHIP_OFFSET)%respawn_at >= 0_i8) then
                        status = COMMAND_OK
                        return
                    end if

                    world%ships(ship)%tracking = target
                else
                    status = COMMAND_OK
                    return
                end if

                refresh = .true.

            case ('Z')
                world%ships(ship)%desired_shield = 0
                world%ships(ship)%shield_power   = 0
                refresh = .true.

            case default
                status = COMMAND_UNIMPLEMENTED
                return
        end select

        status = COMMAND_OK
    end subroutine execute

    elemental logical function integer_argument(value) result(valid)
        real(wp), intent(in) :: value

        valid = (value >= -real(huge(0_i4), wp) .and. value <= real(huge(0_i4), wp))
    end function integer_argument

    subroutine parse(text, instructions, count, status)
        character(*),           intent(in)  :: text
        type(instruction_type), intent(out) :: instructions(:)
        integer(i4),            intent(out) :: count
        integer(i4),            intent(out) :: status

        character   :: a
        integer(i4) :: cursor, digits, dots, first, io_status, parameter

        instructions = instruction_type()

        count  = 0
        status = COMMAND_INVALID
        cursor = 1

        if (len_trim(text) == 0) then
            count  = 1
            status = COMMAND_OK
            return
        end if

        do while (cursor <= len(text))
            call skip_spaces(text, cursor)
            if (cursor > len(text)) exit

            a = text(cursor:cursor)
            if (a < 'A' .or. a > 'Z' .or. count == size(instructions)) return

            cursor = cursor + 1
            count  = count + 1

            instructions(count)%letter = a

            parameter = 1

            do
                call skip_spaces(text, cursor)
                if (cursor > len(text)) exit

                a = text(cursor:cursor)

                if (a >= 'A' .and. a <= 'Z') exit

                if (a == ',' .and. parameter == 1) then
                    parameter = 2
                    cursor    = cursor + 1

                    call skip_spaces(text, cursor)
                    if (cursor > len(text)) exit

                    a = text(cursor:cursor)
                    if (a >= 'A' .and. a <= 'Z') exit
                end if

                first = cursor
                if (a == '+' .or. a == '-') cursor = cursor + 1

                digits = 0
                dots   = 0

                do while (cursor <= len(text))
                    a = text(cursor:cursor)

                    if (a >= '0' .and. a <= '9') then
                        digits = digits + 1
                    else if (a == '.') then
                        dots = dots + 1
                    else
                        exit
                    end if

                    cursor = cursor + 1
                end do

                if (digits == 0 .or. dots > 1) return

                read (text(first:cursor - 1), *, iostat=io_status) instructions(count)%argument(parameter)
                if (io_status /= 0) return

                if (.not. ieee_is_finite(instructions(count)%argument(parameter))) return

                instructions(count)%count = parameter
                call skip_spaces(text, cursor)

                if (cursor > len(text)) exit

                a = text(cursor:cursor)

                if (a >= 'A' .and. a <= 'Z') exit
                if (a /= ',' .or. parameter == 2) return

                parameter = 2
                cursor    = cursor + 1
            end do

            select case (instructions(count)%letter)
                case ('B', 'F', 'H', 'N', 'Z')
                    if (instructions(count)%count /= 0) return

                case ('G')
                    if (instructions(count)%count > 1) return
            end select
        end do

        status = COMMAND_OK
    end subroutine parse

    pure subroutine skip_spaces(text, cursor)
        character(*), intent(in)    :: text
        integer(i4),  intent(inout) :: cursor

        do while (cursor <= len(text))
            if (text(cursor:cursor) /= ' ') exit
            cursor = cursor + 1
        end do
    end subroutine skip_spaces
end module combat_command
