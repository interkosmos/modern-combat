! Author:  Philipp Engel
! Licence: ISC
module combat_report
    use :: combat_clock,  only: CLOCK_TICKS_PER_SECOND
    use :: combat_const
    use :: combat_gorn
    use :: combat_kind
    use :: combat_type,   only: ship_type, world_type
    use :: combat_weapon, only: WEAPON_LASER, weapon_log_type
    implicit none (type, external)
    private

    ! Private parameters.
    character(*), parameter :: SHIP_MARKS    = '123456789+-*/()'
    integer(i4),  parameter :: HEADING_GROUP =  7_i4
    integer(i4),  parameter :: MAP_SIDE      = 15_i4
    real(wp),     parameter :: DEGREES       = 180.0_wp / CONST_PI

    ! Public derived types.
    type, public :: report_type
        character(4096) :: text     = ' '
        integer(i4)     :: length   = 0_i4
        logical         :: overflow = .false.
    end type report_type

    ! Public procedures.
    public :: report_add
    public :: report_gorn_entry
    public :: report_gorn_hits
    public :: report_help
    public :: report_intelligence
    public :: report_names
    public :: report_status
    public :: report_tracking_valid
    public :: report_weapon_hits

    ! Private procedures.
    private :: bearing
    private :: place_map
    private :: report_dayfile
    private :: report_heading_group
    private :: report_map
    private :: report_tracked
    private :: signed_angle
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure subroutine report_add(report, text, preserve)
        type(report_type), intent(inout)        :: report
        character(*),      intent(in)           :: text
        logical,           intent(in), optional :: preserve

        integer(i4) :: count
        logical     :: exact

        exact = .false.
        if (present(preserve)) exact = preserve

        count = len_trim(text) + 1
        if (exact) count = len(text) + 1

        if (count > len(report%text) - report%length) then
            report%overflow = .true.
            return
        end if

        if (exact) then
            report%text(report%length + 1:report%length + count) = text // achar(10)
        else
            report%text(report%length + 1:report%length + count) = trim(text) // achar(10)
        end if

        report%length = report%length + count
    end subroutine report_add

    pure subroutine report_gorn_entry(index, report)
        integer(i4),       intent(in)    :: index
        type(report_type), intent(inout) :: report

        character(80) :: line

        if (index < 1 .or. index > CONST_GORN_BASES) return
        write (line, '("GORN BASE", i2, " JUST ENTERED THE COMBAT ZONE.")') index
        call report_add(report, line)
    end subroutine report_gorn_entry

    pure subroutine report_gorn_hits(world, log, ship, report)
        type(world_type),    intent(in)    :: world
        type(gorn_log_type), intent(in)    :: log
        integer(i4),         intent(in)    :: ship
        type(report_type),   intent(inout) :: report

        character(128) :: line
        character(9)   :: prefix
        integer(i4)    :: i

        if (ship < 1 .or. ship > size(world%ships)) return

        do i = 1, log%count(ship)
            associate (hit => log%hits(i, ship))
                prefix = merge('**BLAM**', '>>PWNG<<', (hit%shield_damage >= 20))

                write (line, '(a9, " GORN", i2, " PHASER HIT SHLD", i2, " FOR ", i3, ":")') &
                    prefix, hit%base, hit%shield, hit%shield_damage

                call report_add(report, line)
            end associate
        end do

        if (log%defeated_by(ship) == 0) return

        write (line, '("S", i2, " - ", a20, " WAS DESTROYED")') ship, world%ships(ship)%name
        call report_add(report, line)

        write (line, '("BY GORN BASE", i2)') log%defeated_by(ship)
        call report_add(report, line)

        call report_add(report, 'YOU JUST BOUGHT THE FARM.')
    end subroutine report_gorn_hits

    pure subroutine report_help(report)
        type(report_type), intent(inout) :: report

        call report_add(report, '      SHORT COMBAT HELP')
        call report_add(report, '      ===== ====== ====')
        call report_add(report, 'FOR MORE HELP, LIST OLD,COMINFO/UN=GAP****.')
        call report_add(report, 'AX,Y -ACCELERATE AT X(KM/SEC:2) FOR Y SECONDS')
        call report_add(report, 'B    -TOGGLES BRIEF MODE (HEADERS ELIMINATED)')
        call report_add(report, 'E    -SEND A MESSAGE TO ALL USERS OF COMBAT')
        call report_add(report, '     /N AT BEGINNING OF LINE SENDS ONLY TO SHIP N')
        call report_add(report, 'F    -GIVES FULL POWER TO BOTH SHIELDS')
        call report_add(report, 'GX   -CHANGE SENSOR RANGE TO X KM.')
        call report_add(report, 'IX   -INTELLIGENCE REPORT (MANY PARAMETERS)')
        call report_add(report, '     I1,N - GIVE PARALLELING DATA FOR SHIP N')
        call report_add(report, '     I2 - GIVE RANGE AND AZIMUTH TO CENTER OF COMBAT ZONE.')
        call report_add(report, '     I3,N - GIVE NAMES AND RELATED DATA ON SHIP N')
        call report_add(report, '     I4 - PRINT DAYFILE')
        call report_add(report, '     I5 - PRINT MAP ACCORDING TO SENSOR RANGE')
        call report_add(report, '     I6 - GIVE DATA ON GORNS')
        call report_add(report, 'LX   -FIRE LASERS WITH X UNITS OF ENERGY')
        call report_add(report, 'MX,Y -FIRE MISSLES AT SHIP(S) X AND Y')
        call report_add(report, 'N    -DO NOTHING (GIVE LATEST STATUS INFO)')
        call report_add(report, 'P    -DISTRIBUTE REPAIR RATE AMONG SHIELDS')
        call report_add(report, 'RX,Y -ROTATE X DEGREES IN Y DEG/SEC (Y MUST BE <7)')
        call report_add(report, 'SX,Y -SET SHIELD X TO POWER OF Y (0<=Y<=25)')
        call report_add(report, 'STOP -SELF DESTRUCT (YOU CHICKEN, YOU)')
        call report_add(report, 'VX   -TRACK SHIP X. (ALL OTHER SHIPS HEADING ARE GIVEN)')
        call report_add(report, 'Z    -ZERO POWER ON BOTH SHIELDS')
        call report_add(report, '-CR- SAME AS N COMMAND')
    end subroutine report_help

    pure subroutine report_intelligence(world, ship, mode, target, report)
        type(world_type),  intent(in)    :: world
        integer(i4),       intent(in)    :: ship
        integer(i4),       intent(in)    :: mode
        integer(i4),       intent(in)    :: target
        type(report_type), intent(inout) :: report

        character(128) :: line
        integer(i4)    :: base, display_index, i
        real(wp)       :: angle, distance, speed, vector(2)

        select case (mode)
            case (1)
                if (target >= 1 .and. target <= size(world%ships)) then
                    if (.not. world%ships(target)%active) return

                    vector = world%ships(target)%motion%velocity - world%ships(ship)%motion%velocity
                    if (target == ship) vector = -world%ships(ship)%motion%velocity

                    display_index = target
                else if (target > CONST_GORN_SHIP_OFFSET .and. target <= CONST_GORN_SHIP_OFFSET + size(world%gorns)) then
                    base = target - CONST_GORN_SHIP_OFFSET
                    if (.not. world%has_gorns .or. world%gorns(base)%respawn_at >= 0_i8) return

                    vector = world%gorns(base)%velocity - world%ships(ship)%motion%velocity

                    display_index = CONST_MAX_SHIPS + base ! Map Gorn target 21–24 to XV(16–19) and print that index.
                else
                    return
                end if

                speed = norm2(vector)
                angle = bearing(vector) - world%ships(ship)%motion%heading

                if (world%ships(ship)%headers) then
                    call report_add(report, 'SP    ROT   SPD OR ROT   SPD')
                end if

                write (line, '(i2, 2(1x, f6.1, 1x, f5.0))') &
                    display_index, signed_angle(angle) * DEGREES, speed, &
                    signed_angle(angle + CONST_PI) * DEGREES, -speed

                call report_add(report, line)

            case (2)
                vector = -world%ships(ship)%motion%position
                angle  = signed_angle(bearing(vector) - world%ships(ship)%motion%heading)

                write (line, '("AZ: ", f6.1, " RNG: ", f8.0, " TO CENTER")') angle * DEGREES, norm2(vector)
                call report_add(report, line)

            case (3)
                call report_names(world, target, world%ships(ship)%headers, report)

            case (4)
                call report_dayfile(world, world%ships(ship)%headers, report)

            case (5)
                call report_map(world, ship, report)

            case (6)
                if (.not. world%has_gorns) return

                if (world%ships(ship)%headers) then
                    call report_add(report, 'GN DMG AZMUTH  RANGE  KLS')
                end if

                do i = 1, size(world%gorns)
                    associate (gorn => world%gorns(i))
                        if (gorn%respawn_at >= 0_i8) cycle

                        vector   = gorn%position - world%ships(ship)%motion%position
                        distance = norm2(vector)
                        angle    = signed_angle(bearing(vector) - world%ships(ship)%motion%heading) * DEGREES

                        if (gorn%radius <= CONST_GORN_COMBAT_RADIUS) then
                            write (line, '(i2, 1x, i2, ":", 1x, f6.1, 1x, i6, i4, " *")') &
                                i, 100 - int(gorn%shield, i4), angle, &
                                int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8), gorn%kills
                        else
                            write (line, '(i2, 1x, i2, ":", 1x, f6.1, 1x, i6, i4)') &
                                i, 100 - int(gorn%shield, i4), angle, &
                                int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8), gorn%kills
                        end if

                        call report_add(report, line)
                    end associate
                end do
        end select
    end subroutine report_intelligence

    pure subroutine report_dayfile(world, headers, report)
        type(world_type),  intent(in)    :: world
        logical,           intent(in)    :: headers
        type(report_type), intent(inout) :: report

        character(80) :: line
        integer(i4)   :: i, slot

        if (headers) then
            call report_add(report, 'SP STA KL TER USERNUM   TIME ON   TIME OFF    COMMANDERS NAME')
        end if

        if (world%dayfiles_head == 0) return

        slot = world%dayfiles_head

        do i = 1, size(world%dayfiles)
            associate (dayfile => world%dayfiles(slot))
                if (dayfile%ship == 0) exit

                write (line, '(i2, 1x, a3, 1x, i2, 1x, o3, 1x, a7, 2(1x, a10), 1x, a20)') &
                    dayfile%ship, dayfile%state, dayfile%kills, dayfile%terminal, dayfile%user, &
                    dayfile%time_on, dayfile%time_off, dayfile%name

                call report_add(report, line(:64), preserve=.true.)
            end associate

            slot = modulo(slot - 2, size(world%dayfiles)) + 1
        end do
    end subroutine report_dayfile

    pure subroutine report_names(world, target, headers, report)
        type(world_type),  intent(in)    :: world
        integer(i4),       intent(in)    :: target
        logical,           intent(in)    :: headers
        type(report_type), intent(inout) :: report

        character(80) :: line
        integer(i4)   :: i

        if (headers) call report_add(report, 'SHP   COMMANDERS NAME   TER USERNUM KL')

        do i = 1, size(world%ships)
            associate (ship => world%ships(i))
                if (target /= 0 .and. target /= i) cycle
                if (.not. ship%active) cycle

                ! No CDC terminal number or authenticated user name is supplied by TCP.
                write (line, '(i2, 1x, a20, 1x, o3, 1x, a7, 1x, i2)') i, ship%name, 0, '', ship%kills

                call report_add(report, line)
            end associate
        end do
    end subroutine report_names

    pure subroutine report_status(world, ship, report)
        type(world_type),  intent(in)    :: world
        integer(i4),       intent(in)    :: ship
        type(report_type), intent(inout) :: report

        character(128) :: line
        integer(i4)    :: i, target
        integer(i8)    :: range, thrust_left, turn_left
        real(wp)       :: azimuth, course, direction, distance, remaining, vector(2)

        associate (player => world%ships(ship))
            if (player%headers) then
                call report_add(report, 'SP DMG P1 P2 SPEED COURSE AZMUTH  RANGE HEADING')
            end if

            if (report_tracking_valid(world, ship)) then
                call report_tracked(world, ship, report)
            else
                do i = 1, size(world%ships)
                    associate (contact => world%ships(i))
                        if (.not. contact%active) cycle

                        if (i == ship) then
                            course = signed_angle(player%motion%heading - bearing(player%motion%velocity))

                            write (line, '(i2, 1x, i2, ":", 2i3, 1x, f5.0, 1x, f6.1)') &
                                ship, player%damage, player%shield_power, norm2(player%motion%velocity), course * DEGREES
                        else
                            vector    = contact%motion%position - player%motion%position
                            direction = bearing(vector)
                            distance  = norm2(vector)
                            azimuth   = signed_angle(direction - player%motion%heading)

                            ! The original implementation compares truncated integer range, not real distance.
                            range = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)

                            if (range > int(player%sensor_range, i8) .and. abs(azimuth) >= CONST_PI / 12.0_wp) then
                                write (line, '(i2)') i
                            else
                                direction = direction - CONST_PI
                                course    = signed_angle(direction - bearing(contact%motion%velocity))

                                ! Format 28 lacks the damage descriptor in the original version; restore I2.
                                write (line, '(i2, 1x, i2, ":", 2i3, 1x, f5.0, 1x, f6.1, 1x, f6.1, 1x, i6, 1x, f6.1)') &
                                    i, contact%damage, contact%shield_power, norm2(contact%motion%velocity), &
                                    course * DEGREES, azimuth * DEGREES, range, &
                                    signed_angle(direction - contact%motion%heading) * DEGREES
                            end if
                        end if

                        call report_add(report, line)
                    end associate
                end do

                if (world%has_gorns) then
                    do i = 1, size(world%gorns)
                        associate (gorn => world%gorns(i))
                            if (gorn%respawn_at >= 0_i8) cycle

                            vector   = gorn%position - player%motion%position
                            distance = norm2(vector)
                            range    = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)

                            if (range > int(player%sensor_range, i8)) cycle

                            direction = bearing(vector)
                            azimuth   = signed_angle(direction - player%motion%heading)
                            course    = signed_angle(direction - CONST_PI - bearing(gorn%velocity))

                            target    = gorn_target(world, i)
                            remaining = 0.0_wp

                            if (target /= 0) then
                                vector    = world%ships(target)%motion%position - gorn%position
                                remaining = signed_angle(direction - CONST_PI - bearing(vector))
                            end if

                            write (line, '(i2, 1x, i2, ":  -  - ", f5.0, 1x, f6.1, 1x, f6.1, 1x, i6, 1x, f6.1)') &
                                i + 20, 100 - int(gorn%shield, i4), norm2(gorn%velocity), &
                                course * DEGREES, azimuth * DEGREES, range, remaining * DEGREES

                            call report_add(report, line)
                        end associate
                    end do
                end if
            end if

            if (player%headers) call report_add(report, 'ENERGY DMG1 DMG2 T1/M1/T2 T3 ACEL/TIM  DEG/TIM HEAT')

            thrust_left = max(0_i8, player%motion%thrust_until - player%motion%last_update) / CLOCK_TICKS_PER_SECOND
            turn_left   = max(0_i8, player%motion%turn_until - player%motion%last_update) / CLOCK_TICKS_PER_SECOND
            remaining   = real(max(0_i8, player%motion%turn_until - player%motion%last_update), wp) / real(CLOCK_TICKS_PER_SECOND, wp) * player%motion%angular_rate * DEGREES

            write (line, '(i6, 2(1x, i3, ":"), 1x, i2, "/", i2, "/", i2, 1x, i2, 1x, f4.1, "/", i3, 1x, i4, "/", i3, 1x, i4)') &
                player%energy, player%shield_damage, player%cooldown(1), player%missiles, player%cooldown(2:3), &
                player%motion%acceleration, thrust_left, int(remaining, i4), turn_left, player%heat

            call report_add(report, line)
        end associate
    end subroutine report_status

    pure logical function report_tracking_valid(world, ship) result(valid)
        type(world_type), intent(in) :: world
        integer(i4),      intent(in) :: ship

        valid = .false.
        if (ship < 1 .or. ship > size(world%ships)) return

        associate (target => world%ships(ship)%tracking)
            if (target >= 1 .and. target <= size(world%ships)) then
                valid = (target /= ship .and. world%ships(target)%active .and. world%ships(target)%damage < CONST_MAX_DAMAGE)
            else if (target > CONST_GORN_SHIP_OFFSET .and. target <= CONST_GORN_SHIP_OFFSET + size(world%gorns)) then
                if (.not. world%has_gorns) return
                valid = (world%gorns(target - CONST_GORN_SHIP_OFFSET)%respawn_at < 0_i8)
            end if
        end associate
    end function report_tracking_valid

    pure subroutine report_weapon_hits(world, log, observer, report)
        character(*), parameter :: KIND_NAMES(2) = [ 'LSR', 'MSL' ]

        type(world_type),      intent(in)    :: world
        type(weapon_log_type), intent(in)    :: log
        integer(i4),           intent(in)    :: observer
        type(report_type),     intent(inout) :: report

        character(128) :: line
        character(8)   :: prefix
        integer(i4)    :: i

        do i = 1, log%count
            associate (hit => log%hits(i))
                if (observer /= hit%attacker .and. observer /= hit%target) cycle

                if (hit%target > CONST_GORN_SHIP_OFFSET) then
                    if (observer /= hit%attacker) cycle

                    write (line, '(a3, " HIT GORN BASE", i2, " FOR ", i3, ":")') &
                        KIND_NAMES(hit%kind), hit%target - CONST_GORN_SHIP_OFFSET, hit%shield_damage

                    call report_add(report, line)

                    if (hit%lethal) then
                        write (line, '("** GORN BASE", i2, " WAS DESTROYED **")') hit%target - CONST_GORN_SHIP_OFFSET
                        call report_add(report, line)

                        write (line, '("BY S", i2, " - ", a20)') observer, world%ships(observer)%name
                        call report_add(report, line)
                    end if

                    cycle
                end if

                if (observer == hit%attacker) then
                    write (line, '(a3, " HIT SHLD", i2, " OF S", i2, " FOR ", i3, ":")') &
                        KIND_NAMES(hit%kind), hit%shield, hit%target, hit%shield_damage
                else
                    prefix = merge('**BLAM**', '>>PWNG<<', (hit%shield_damage >= 20))

                    write (line, '(a8, " S", i2, 1x, a3, " HIT SHLD", i2, " FOR ", i3, ":")') &
                        prefix, hit%attacker, KIND_NAMES(hit%kind), hit%shield, hit%shield_damage
                end if

                call report_add(report, line)
                if (.not. hit%lethal) cycle

                write (line, '("S", i2, " - ", a20, 1x, a)') hit%target, world%ships(hit%target)%name, 'WAS DESTROYED'
                call report_add(report, line)

                write (line, '("BY S", i2, " - ", a20)') hit%attacker, world%ships(hit%attacker)%name
                call report_add(report, line)

                if (observer == hit%target) call report_add(report, 'YOU JUST BOUGHT THE FARM.')
            end associate
        end do
    end subroutine report_weapon_hits

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    pure real(wp) function bearing(vector) result(angle)
        real(wp), intent(in) :: vector(2)

        ! Deterministic display convention for a directionless vector; never alter state.
        angle = 0.0_wp
        if (maxval(abs(vector)) > 0.0_wp) angle = atan2(vector(2), vector(1))
    end function bearing

    pure subroutine place_map(grid, offset, heading, range, segment, symbol)
        character(2), intent(inout) :: grid(MAP_SIDE, MAP_SIDE)
        real(wp),     intent(in)    :: offset(2)
        real(wp),     intent(in)    :: heading
        integer(i4),  intent(in)    :: range
        integer(i8),  intent(in)    :: segment
        character(2), intent(in)    :: symbol

        integer(i8) :: x, y
        real(wp)    :: forward, lateral, limit
        real(wp)    :: cosine, sine

        cosine = cos(heading)
        sine   = sin(heading)

        forward = offset(1) * cosine + offset(2) * sine
        lateral = offset(2) * cosine - offset(1) * sine

        limit = real(range, wp) + real(segment, wp)
        if (abs(forward) > limit .or. abs(lateral) > limit) return

        ! IFIX in the original truncates before the range offset and integer division.
        x = (int(forward, i8) + int(range, i8)) / segment + 1_i8
        y = (int(lateral, i8) + int(range, i8)) / segment + 1_i8

        if (x < 1_i8 .or. x > MAP_SIDE .or. y < 1_i8 .or. y > MAP_SIDE) return

        if (grid(x, y) == '  ') then
            grid(x, y) = symbol
        else
            grid(x, y) = '**'
        end if
    end subroutine place_map

    pure subroutine report_heading_group(slots, count, headers, report)
        character(10),      intent(in)    :: slots(HEADING_GROUP)
        integer(i4),        intent(in)    :: count
        logical,            intent(in)    :: headers
        type(report_type),  intent(inout) :: report

        character(1 + 10 * HEADING_GROUP) :: line
        integer(i4)                       :: i, first

        if (count < 1 .or. count > size(slots)) return

        if (headers) then
            line = ' '

            do i = 1, count
                first = 2 + 10 * (i - 1)
                line(first:first + 9) = ' S HEADNG '
            end do

            call report_add(report, line(:1 + 10 * count), preserve=.true.)
        end if

        line = ' '

        do i = 1, count
            first = 2 + 10 * (i - 1)
            line(first:first + 9) = slots(i)
        end do

        call report_add(report, line(:1 + 10 * count), preserve=.true.)
    end subroutine report_heading_group

    pure subroutine report_map(world, ship, report)
        integer, parameter :: LINE_LEN = 2 * MAP_SIDE

        type(world_type),  intent(in)    :: world
        integer(i4),       intent(in)    :: ship
        type(report_type), intent(inout) :: report

        character(2)        :: grid(MAP_SIDE, MAP_SIDE), symbol
        character(LINE_LEN) :: line
        character(32)       :: header
        integer(i4)         :: column, i, row, side
        integer(i8)         :: segment
        real(wp)            :: heading, origin(2)

        ! 15 cells per axis, two display characters per cell.
        segment = (2_i8 * int(world%ships(ship)%sensor_range, i8)) / MAP_SIDE
        if (segment <= 0_i8) return

        grid    = '  '
        heading = world%ships(ship)%motion%heading
        origin  = world%ships(ship)%motion%position

        if (world%ships(ship)%headers) then
            write (header, '(i7, " KM./SIDE")') segment
            call report_add(report, header)
            call report_add(report, ' 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5')
        end if

        call place_map(grid, -origin, heading, world%ships(ship)%sensor_range, segment, '+ ')

        do i = 1, size(world%ships)
            if (.not. world%ships(i)%active) cycle

            symbol = 'S' // SHIP_MARKS(i:i)
            call place_map(grid, world%ships(i)%motion%position - origin, heading, world%ships(ship)%sensor_range, segment, symbol)
        end do

        if (world%has_gorns) then
            do i = 1, size(world%gorns)
                if (world%gorns(i)%respawn_at >= 0_i8) cycle

                symbol = 'G' // achar(iachar('0') + i)
                call place_map(grid, world%gorns(i)%position - origin, heading, world%ships(ship)%sensor_range, segment, symbol)
            end do
        end if

        do row = MAP_SIDE, 1, -1
            do column = 1, MAP_SIDE
                side = 2 * column - 1
                line(side:side + 1) = grid(row, column)
            end do

            call report_add(report, line, preserve=.true.)
        end do
    end subroutine report_map

    pure subroutine report_tracked(world, ship, report)
        type(world_type),  intent(in)    :: world
        integer(i4),       intent(in)    :: ship
        type(report_type), intent(inout) :: report

        character(10)  :: slots(HEADING_GROUP)
        character(128) :: line
        integer(i4)    :: base, count, index, label, victim
        integer(i8)    :: range
        real(wp)       :: azimuth, course, direction, distance, heading, remaining, vector(2)

        associate (target => world%ships(ship)%tracking)
            if (target <= size(world%ships)) then
                vector    = world%ships(target)%motion%position - world%ships(ship)%motion%position
                direction = bearing(vector)
                distance  = norm2(vector)
                range     = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)
                azimuth   = signed_angle(direction - world%ships(ship)%motion%heading)
                direction = direction - CONST_PI
                course    = signed_angle(direction - bearing(world%ships(target)%motion%velocity))

                write (line, '(i2, 1x, i2, ":", 2i3, 1x, f5.0, 1x, f6.1, 1x, f6.1, 1x, i6, 1x, f6.1)') &
                    target, world%ships(target)%damage, world%ships(target)%shield_power, &
                    norm2(world%ships(target)%motion%velocity), course * DEGREES, azimuth * DEGREES, range, &
                    signed_angle(direction - world%ships(target)%motion%heading) * DEGREES
            else
                base      = target - CONST_GORN_SHIP_OFFSET
                vector    = world%gorns(base)%position - world%ships(ship)%motion%position
                direction = bearing(vector)
                distance  = norm2(vector)
                range     = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)
                azimuth   = signed_angle(direction - world%ships(ship)%motion%heading)
                course    = signed_angle(direction - CONST_PI - bearing(world%gorns(base)%velocity))
                index     = gorn_target(world, base)
                remaining = 0.0_wp

                if (index /= 0) then
                    vector    = world%ships(index)%motion%position - world%gorns(base)%position
                    remaining = signed_angle(direction - CONST_PI - bearing(vector))
                end if

                write (line, '(i2, 1x, i2, ":  -  - ", f5.0, 1x, f6.1, 1x, f6.1, 1x, i6, 1x, f6.1)') &
                    target, 100 - int(world%gorns(base)%shield, i4), norm2(world%gorns(base)%velocity), &
                    course * DEGREES, azimuth * DEGREES, range, remaining * DEGREES
            end if

            call report_add(report, line)

            course = signed_angle(world%ships(ship)%motion%heading - bearing(world%ships(ship)%motion%velocity))

            write (line, '(i2, 1x, i2, ":", 2i3, 1x, f5.0, 1x, f6.1)') &
                ship, world%ships(ship)%damage, world%ships(ship)%shield_power, &
                norm2(world%ships(ship)%motion%velocity), course * DEGREES

            call report_add(report, line)

            count = 0

            do index = 1, size(world%ships)
                if (index == ship .or. index == target .or. .not. world%ships(index)%active) cycle

                vector   = world%ships(index)%motion%position - world%ships(ship)%motion%position
                distance = norm2(vector)
                range    = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)

                if (range >= int(world%ships(ship)%sensor_range, i8)) cycle

                heading = signed_angle(bearing(-vector) - world%ships(index)%motion%heading)
                count   = count + 1

                write (slots(count), '(i2, "/", f6.1, ")")') index, heading * DEGREES

                if (count == size(slots)) then
                    call report_heading_group(slots, count, world%ships(ship)%headers, report)
                    count = 0
                end if
            end do

            if (world%has_gorns) then
                do base = 1, size(world%gorns)
                    label = base + CONST_GORN_SHIP_OFFSET
                    if (label == target .or. world%gorns(base)%respawn_at >= 0_i8) cycle

                    vector   = world%gorns(base)%position - world%ships(ship)%motion%position
                    distance = norm2(vector)
                    range    = int(min(distance, real(huge(0_i8), wp) / 2.0_wp), i8)

                    if (range >= int(world%ships(ship)%sensor_range, i8)) cycle

                    direction = bearing(vector) - CONST_PI
                    victim    = gorn_target(world, base)
                    heading   = 0.0_wp

                    if (victim /= 0) then
                        vector  = world%ships(victim)%motion%position - world%gorns(base)%position
                        heading = signed_angle(direction - bearing(vector))
                    end if

                    count = count + 1

                    write (slots(count), '(i2, "/", f6.1, ")")') label, heading * DEGREES

                    if (count == size(slots)) then
                        call report_heading_group(slots, count, world%ships(ship)%headers, report)
                        count = 0
                    end if
                end do
            end if

            if (count > 0) call report_heading_group(slots, count, world%ships(ship)%headers, report)
        end associate
    end subroutine report_tracked

    elemental real(wp) function signed_angle(angle) result(value)
        real(wp), intent(in) :: angle

        ! Signed half-turn convention of PICUT().
        value = sign(1.0_wp, angle) * (abs(angle) - CONST_TAU * aint((CONST_PI + abs(angle)) / CONST_TAU))
    end function signed_angle
end module combat_report
