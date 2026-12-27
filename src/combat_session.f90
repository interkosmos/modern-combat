! Author:  Philipp Engel
! Licence: ISC
module combat_session
    use :: combat_clock
    use :: combat_command
    use :: combat_const
    use :: combat_event
    use :: combat_gorn
    use :: combat_kind
    use :: combat_log
    use :: combat_report
    use :: combat_string
    use :: combat_type
    use :: combat_weapon
    use :: combat_world
    implicit none (type, external)
    private

    ! Private parameters.
    integer(i4), parameter, private :: STATE_CLOSING = 0
    integer(i4), parameter, private :: STATE_COMMAND = 1
    integer(i4), parameter, private :: STATE_MESSAGE = 2
    integer(i4), parameter, private :: STATE_NAME    = 3

    ! Private derived types.
    type :: session_type
        integer(i4)                  :: id      = 0_i4
        integer(i4)                  :: state   = STATE_NAME
        integer(i4)                  :: ship    = 0_i4
        character(CONST_COMMAND_LEN) :: pending = ' '
    end type session_type

    ! Private module variables.
    integer(i8),        save :: announced_gorns(CONST_GORN_BASES) = 0_i8
    logical,            save :: active                            = .false.
    logical,            save :: failed                            = .false.
    type(clock_type),   save :: clock                             = clock_type()
    type(session_type), save :: sessions(EVENT_MAX_CONNECTIONS)   = session_type()
    type(world_type),   save :: world                             = world_type()

    ! Public procedures.
    public :: session_run

    ! Private procedures.
    private :: close_session
    private :: connected
    private :: dayfile_time
    private :: disconnected
    private :: fail
    private :: find_session
    private :: handle_command
    private :: input
    private :: message_input
    private :: send_departure_notice
    private :: send_gorn_hit_notices
    private :: send_gorn_notices
    private :: send_message
    private :: send_report
    private :: send_ship_notice
    private :: send_weapon_notices
    private :: send_world_notice
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine session_run(address, port, status)
        character(*), intent(in)  :: address
        integer(i4),  intent(in)  :: port
        integer(i4),  intent(out) :: status

        integer(i4) :: rc

        status = EVENT_INVALID
        if (active) return

        status = EVENT_IO_ERROR
        call clock_init(clock, rc)
        if (rc /= CLOCK_OK) return

        announced_gorns = 0_i8

        failed = .false.
        active = .true.

        sessions = session_type()
        world    = world_type()

        call event_run(address, port, connected, input, disconnected, status)

        active = .false.
        if (failed) status = EVENT_IO_ERROR
    end subroutine session_run

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    subroutine close_session(slot)
        integer(i4), intent(in) :: slot

        integer(i4) :: rc

        sessions(slot)%state = STATE_CLOSING
        call event_disconnect(sessions(slot)%id, rc)
        if (rc /= EVENT_OK) call fail('Session disconnect invariant failed')
    end subroutine close_session

    subroutine connected(id)
        integer(i4), intent(in) :: id

        integer(i4)       :: rc, slot
        type(report_type) :: report

        do slot = 1, size(sessions)
            if (sessions(slot)%id == 0) exit
        end do

        if (slot > size(sessions)) then
            call fail('Session capacity invariant failed')
            return
        end if

        sessions(slot) = session_type(id=id)

        call world_reserve(world, id, sessions(slot)%ship, rc)

        if (rc == WORLD_FULL) then
            call report_add(report, 'ALL SHIPS ARE IN USE - TRY AGAIN LATER')
            call send_report(slot, report)
            call close_session(slot)
            return
        else if (rc /= WORLD_OK) then
            call fail('Ship reservation invariant failed')
            return
        end if

        ! Only the established banner suffix; unavailable CDC time fields are not invented.
        call report_add(report, 'COMBAT IV+, ETC.')
        call report_add(report, 'LIST COMBATI/UN=GMCS001 FOR INFO. STOP TO QUIT. H FOR HELP.')
        call report_add(report, 'NAME')

        call send_report(slot, report)
    end subroutine connected

    function dayfile_time() result(time)
        character(10) :: time

        character(CLOCK_TIMESTAMP_LEN) :: timestamp
        integer(i4)                    :: rc

        time = ''
        call clock_timestamp(timestamp, rc)
        if (rc == CLOCK_OK) time = timestamp(12:19)
    end function dayfile_time

    subroutine disconnected(id, reason)
        integer(i4), intent(in) :: id
        integer(i4), intent(in) :: reason

        integer(i4) :: rc, slot

        slot = find_session(id)
        if (slot == 0) return

        associate (session => sessions(slot))
            if (session%ship /= 0) then
                if (reason /= EVENT_ADMIN_CLOSED) then
                    if (world%ships(session%ship)%active) then
                        call send_departure_notice(slot)
                    end if

                    call weapon_depart(world, session%ship, rc)
                    if (rc /= WEAPON_OK) call fail('Departure reward invariant failed')

                    if (world%ships(session%ship)%active) then
                        call world_dayfile_depart(world, session%ship, 'HNG', dayfile_time())
                    end if
                end if

                call world_release(world, id, rc)
                if (rc /= WORLD_OK) call fail('Ship release invariant failed')
            end if

            session = session_type()
        end associate

        ! Administrative closure is never a defeat.
        if (reason == EVENT_ADMIN_CLOSED) return
    end subroutine disconnected

    subroutine fail(message)
        character(*), intent(in) :: message

        failed = .true.
        call log_error(message)
        call event_shutdown()
    end subroutine fail

    integer(i4) function find_session(id) result(slot)
        integer(i4), intent(in) :: id

        do slot = 1, size(sessions)
            associate (session => sessions(slot))
                if (session%id == id) return
            end associate
        end do

        slot = 0
    end function find_session

    subroutine handle_command(slot, line, time)
        integer(i4),  intent(in) :: slot
        character(*), intent(in) :: line
        integer(i8),  intent(in) :: time

        integer(i4)           :: position, rc, reason
        logical               :: depart
        type(report_type)     :: report
        type(weapon_log_type) :: hits
        type(gorn_log_type)   :: gorn_hits

        if (len_trim(line) > CONST_COMMAND_LEN) then
            call report_add(report, 'INVALID COMMAND. STATE UNCHANGED.')
            call report_add(report, 'CMDS')
            call send_report(slot, report)
            return
        end if

        reason   = COMMAND_DEPART_NONE
        position = index(line, 'E')

        associate (session => sessions(slot), ship => world%ships(sessions(slot)%ship))
            if (position == 0) then
                call command_execute(world, session%ship, line, time, report, depart, rc, hits, gorn_hits, reason)
            else
                ! The original resumes parsing after E’s second input line.
                session%pending = line(position + 1:)

                if (len_trim(line(:position - 1)) == 0) then
                    report    = report_type()
                    hits      = weapon_log_type()
                    gorn_hits = gorn_log_type()
                    depart    = .false.

                    call world_update(world, time, rc, gorn_hits)

                    if (rc == WORLD_OK) then
                        call world_dayfile_defeats(world, gorn_hits)
                        if (.not. ship%active) depart = .true.

                        rc = COMMAND_OK
                        if (ship%energy == 0 .and. .not. depart) then
                            call command_execute(world, session%ship, 'N', time, report, depart, rc, hits, departure_reason=reason)
                        end if
                    else
                        rc = COMMAND_ERROR
                    end if
                else
                    call command_execute(world, session%ship, line(:position - 1), time, report, depart, rc, hits, gorn_hits, reason)
                end if
            end if

            select case (rc)
                case (COMMAND_OK)
                    call world_dayfile_time(world, dayfile_time())
                    call send_gorn_notices()
                    call send_gorn_hit_notices(gorn_hits)
                    call send_weapon_notices(hits)

                    if (session%state == STATE_CLOSING) return

                    select case (reason)
                        case (COMMAND_DEPART_POWER); call send_ship_notice(session%ship, 'LOST ALL POWER')
                        case (COMMAND_DEPART_SELF);  call send_ship_notice(session%ship, 'SELF-DESTRUCTED')
                    end select

                case (COMMAND_INVALID)
                    call report_add(report, 'INVALID COMMAND. STATE UNCHANGED.')

                case (COMMAND_UNIMPLEMENTED)
                    call report_add(report, 'COMMAND NOT IMPLEMENTED YET. STATE UNCHANGED.')

                case (COMMAND_ERROR)
                    call fail('Command evaluation failed')
                    return

                case default
                    call fail('Unknown command status')
                    return
            end select

            if (position /= 0 .and. rc == COMMAND_OK .and. .not. depart) then
                call send_report(slot, report)
                if (session%state == STATE_CLOSING) return

                session%state = STATE_MESSAGE
                call event_send_text(session%id, 'MESSAGE:' // achar(10), rc)
                if (rc /= EVENT_OK) session%state = STATE_CLOSING
                return
            end if

            session%pending = ''
            if (.not. depart) call report_add(report, 'CMDS')

            call send_report(slot, report)

            if (depart .and. session%state /= STATE_CLOSING) call close_session(slot)
        end associate
    end subroutine handle_command

    subroutine input(id, line)
        integer(i4),  intent(in) :: id
        character(*), intent(in) :: line

        character(len(line))  :: text
        integer(i4)           :: rc, ship, slot
        integer(i8)           :: time
        type(gorn_log_type)   :: gorn_hits
        type(report_type)     :: report

        slot = find_session(id)
        if (slot == 0) return

        associate (session => sessions(slot))
            if (session%state == STATE_CLOSING) return

            text = string_uppercase(line)

            if (session%state == STATE_MESSAGE) then
                call message_input(slot, text)
                return
            end if

            ship = session%ship

            if (session%state == STATE_NAME) then
                if (trim(adjustl(text)) == 'STOP') then
                    call close_session(slot)
                    return
                end if

                if (len_trim(text) == 0 .or. len_trim(text) > CONST_NAME_LEN) then
                    if (len_trim(text) > CONST_NAME_LEN) then
                        call report_add(report, 'NAME MUST FIT IN 20 CHARACTERS.')
                    end if

                    call report_add(report, 'NAME')
                    call send_report(slot, report)

                    return
                end if
            end if

            call clock_now(clock, time, rc)

            if (rc /= CLOCK_OK) then
                call fail('Simulation clock failed')
                return
            end if

            if (session%state == STATE_NAME) then
                call world_update(world, time, rc, gorn_hits)

                if (rc /= WORLD_OK) then
                    call fail('Admission world update failed')
                    return
                end if

                call world_dayfile_defeats(world, gorn_hits)
                call world_dayfile_time(world, dayfile_time())

                call world_admit(world, ship, text, time, rc, dayfile_time())

                if (rc /= WORLD_OK) then
                    call fail('Ship admission invariant failed')
                    return
                end if

                session%state = STATE_COMMAND

                call send_ship_notice(ship, 'APPEARED')
                call send_gorn_notices()
                call send_gorn_hit_notices(gorn_hits)

                call report_names(world, 0, .false., report)
                call report_status(world, ship, report)
            else
                call handle_command(slot, text, time)
                return
            end if

            call report_add(report, 'CMDS')
            call send_report(slot, report)
        end associate
    end subroutine input

    subroutine message_input(slot, line)
        integer(i4),  intent(in) :: slot
        character(*), intent(in) :: line

        character(CONST_COMMAND_LEN) :: pending
        integer(i4)                     :: rc, target
        integer(i8)                     :: time
        type(report_type)               :: report

        if (len(line) > CONST_COMMAND_LEN) then
            call report_add(report, 'MESSAGE MUST FIT IN 70 CHARACTERS.')
            call report_add(report, 'MESSAGE:')
            call send_report(slot, report)
            return
        end if

        if (len_trim(line) /= 0) then
            target = 0

            if (len(line) >= 2) then
                if (line(1:1) == '/' .and. line(2:2) >= '1' .and. line(2:2) <= '9') then
                    target = iachar(line(2:2)) - iachar('0')

                    if (len(line) >= 3) then
                        if (line(3:3) >= '0' .and. line(3:3) <= '9') then
                            target = target * 10 + iachar(line(3:3)) - iachar('0')
                        end if
                    end if
                end if
            end if

            if (target > size(world%ships)) then
                ! Original implementation silently discards destinations beyond ship 15.
            else if (target > 0) then
                if (.not. world%ships(target)%active) then
                    call report_add(report, 'NON-EXISTANT SHIP.')
                    call send_report(slot, report)
                else
                    call send_message(slot, target, line)
                end if
            else
                call send_message(slot, 0, line)
            end if
        end if

        associate (session => sessions(slot))
            if (session%state == STATE_CLOSING) return

            pending = session%pending

            session%pending = ' '
            session%state   = STATE_COMMAND

            if (len_trim(pending) == 0) then
                call event_send_text(session%id, 'CMDS' // achar(10), rc)
                if (rc /= EVENT_OK) session%state = STATE_CLOSING
                return
            end if
        end associate

        call clock_now(clock, time, rc)

        if (rc /= CLOCK_OK) then
            call fail('Simulation clock failed')
            return
        end if

        call handle_command(slot, trim(pending), time)
    end subroutine message_input

    subroutine send_departure_notice(slot)
        integer(i4), intent(in) :: slot

        call send_ship_notice(sessions(slot)%ship, 'HUNGUP.')
    end subroutine send_departure_notice

    subroutine send_gorn_hit_notices(hits)
        type(gorn_log_type), intent(in) :: hits

        character(80)     :: line
        integer(i4)       :: session, slot
        type(report_type) :: notice

        do slot = 1, size(world%ships)
            associate (ship => world%ships(slot))
                if (hits%count(slot) == 0 .and. hits%defeated_by(slot) == 0) cycle

                notice  = report_type()
                session = find_session(ship%owner_id)

                if (session /= 0) then
                    if (sessions(session)%state /= STATE_CLOSING) then
                        call report_gorn_hits(world, hits, slot, notice)
                        call send_report(session, notice)

                        if (hits%defeated_by(slot) > 0 .and. sessions(session)%state /= STATE_CLOSING) then
                            call close_session(session)
                        end if
                    end if
                end if

                if (hits%defeated_by(slot) > 0) then
                    notice = report_type()

                    write (line, '("S", i2, " - ", a20, " WAS DESTROYED")') slot, ship%name
                    call report_add(notice, line)

                    write (line, '("BY GORN BASE", i2)') hits%defeated_by(slot)
                    call report_add(notice, line)

                    call send_world_notice(notice, slot, 0_i4)
                end if
            end associate
        end do
    end subroutine send_gorn_hit_notices

    subroutine send_gorn_notices()
        integer(i4)       :: i, j
        type(report_type) :: notice

        if (.not. world%has_gorns) return

        do i = 1, size(world%gorns)
            associate (announced_gorn => announced_gorns(i), gorn => world%gorns(i))
                if (gorn%zone_entries == announced_gorn) cycle

                announced_gorn = gorn%zone_entries

                notice = report_type()
                call report_gorn_entry(i, notice)

                do j = 1, size(sessions)
                    associate (session => sessions(j))
                        if (session%id == 0 .or. session%state == STATE_CLOSING) cycle
                        call send_report(j, notice)
                    end associate
                end do
            end associate
        end do
    end subroutine send_gorn_notices

    subroutine send_message(slot, target, line)
        integer(i4),  intent(in) :: slot
        integer(i4),  intent(in) :: target
        character(*), intent(in) :: line

        character(CONST_COMMAND_LEN)     :: body
        character(CONST_COMMAND_LEN + 4) :: message
        integer(i4)                      :: rc, recipient

        body = line

        if (target == 0) then
            write (message, '(a1, i2, 1x, a70)') 'S', sessions(slot)%ship, body
        else
            write (message, '(a1, i2, 1x, a70)') '#', sessions(slot)%ship, body
        end if

        do recipient = 1, size(sessions)
            associate (session => sessions(recipient))
                if (session%id == 0) cycle
                if (target == 0 .and. recipient == slot) cycle
                if (target /= 0 .and. session%ship /= target) cycle
                if (session%state == STATE_NAME .or. session%state == STATE_CLOSING) cycle

                call event_send_text(session%id, trim(message) // achar(10), rc)
                if (rc /= EVENT_OK) session%state = STATE_CLOSING
            end associate
        end do
    end subroutine send_message

    subroutine send_report(slot, report)
        integer(i4),       intent(in) :: slot
        type(report_type), intent(in) :: report

        integer(i4) :: rc

        if (report%overflow) then
            call fail('Report capacity invariant failed')
            return
        end if

        if (report%length == 0) return

        associate (session => sessions(slot))
            call event_send_text(session%id, string_uppercase(report%text(:report%length)), rc)
            if (rc /= EVENT_OK) session%state = STATE_CLOSING ! Transport failures already schedule an isolated disconnect.
        end associate
    end subroutine send_report

    subroutine send_ship_notice(ship, action)
        integer(i4),  intent(in) :: ship
        character(*), intent(in) :: action

        character(42)     :: line
        type(report_type) :: notice

        if (ship < 1 .or. ship > size(world%ships)) return
        if (len_trim(action) > 15) return

        write (line, '("S", i2, " - ", a20, 1x, a)') ship, world%ships(ship)%name, trim(action)

        call report_add(notice, line)
        call send_world_notice(notice, ship, 0_i4)
    end subroutine send_ship_notice

    subroutine send_weapon_notices(hits)
        type(weapon_log_type), intent(in) :: hits

        character(80)     :: line
        integer(i4)       :: i, slot
        logical           :: lethal
        logical           :: notified(size(world%ships))
        type(report_type) :: notice

        notified = .false.

        do i = 1, hits%count
            associate (target => hits%hits(i)%target)
                if (target > CONST_GORN_SHIP_OFFSET) cycle

                if (notified(target)) cycle
                notified(target) = .true.

                slot = find_session(world%ships(target)%owner_id)

                if (slot == 0) cycle
                if (sessions(slot)%state == STATE_NAME .or. sessions(slot)%state == STATE_CLOSING) cycle

                notice = report_type()
                call report_weapon_hits(world, hits, target, notice)
                call send_report(slot, notice)

                lethal = any(hits%hits(:hits%count)%target == target .and. hits%hits(:hits%count)%lethal)
                if (lethal .and. sessions(slot)%state /= STATE_CLOSING) call close_session(slot)
            end associate
        end do

        do i = 1, hits%count
            associate (hit => hits%hits(i))
                if (.not. hit%lethal) cycle

                notice = report_type()

                associate (attacker_ship => world%ships(hit%attacker), target => hit%target)
                    if (target <= CONST_GORN_SHIP_OFFSET) then
                        write (line, '("S", i2, " - ", a20, " WAS DESTROYED")') target, world%ships(target)%name
                        call report_add(notice, line)

                        write (line, '("BY S", i2, " - ", a20)') hit%attacker, attacker_ship%name
                        call report_add(notice, line)

                        call send_world_notice(notice, target, hit%attacker)
                    else
                        write (line, '("** GORN BASE", i2, " WAS DESTROYED **")') target - CONST_GORN_SHIP_OFFSET
                        call report_add(notice, line)

                        write (line, '("BY S", i2, " - ", a20)') hit%attacker, attacker_ship%name
                        call report_add(notice, line)

                        call send_world_notice(notice, 0_i4, hit%attacker)
                    end if
                end associate
            end associate
        end do
    end subroutine send_weapon_notices

    subroutine send_world_notice(report, excluded_ship, excluded_attacker)
        type(report_type), intent(in) :: report
        integer(i4),       intent(in) :: excluded_ship
        integer(i4),       intent(in) :: excluded_attacker

        integer(i4) :: recipient, ship

        do recipient = 1, size(sessions)
            associate (session => sessions(recipient))
                if (session%id == 0) cycle
                if (session%state == STATE_NAME .or. session%state == STATE_CLOSING) cycle

                ship = session%ship
                if (ship == excluded_ship .or. ship == excluded_attacker) cycle
                if (ship < 1 .or. ship > size(world%ships)) cycle
                if (.not. world%ships(ship)%active) cycle

                call send_report(recipient, report)
            end associate
        end do
    end subroutine send_world_notice
end module combat_session
