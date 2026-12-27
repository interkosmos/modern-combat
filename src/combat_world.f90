! Author:  Philipp Engel
! Licence: ISC
module combat_world
    use :: combat_clock
    use :: combat_const
    use :: combat_gorn
    use :: combat_kind
    use :: combat_physics
    use :: combat_prng
    use :: combat_resource
    use :: combat_type
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: WORLD_OK    = 0
    integer(i4), parameter, public :: WORLD_FULL  = 1
    integer(i4), parameter, public :: WORLD_ERROR = 2

    ! Private parameters.
    integer(i4), parameter :: GORN_TERMINAL = int(o'777')

    ! Public procedures.
    public :: world_admit
    public :: world_dayfile_depart
    public :: world_dayfile_defeats
    public :: world_dayfile_gorn
    public :: world_dayfile_time
    public :: world_release
    public :: world_reserve
    public :: world_update

    ! Private procedures.
    private :: advance
    private :: advance_empty
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine world_admit(world, ship, name, time, status, timestamp)
        type(world_type), intent(inout)        :: world
        integer(i4),      intent(in)           :: ship
        character(*),     intent(in)           :: name
        integer(i8),      intent(in)           :: time
        integer(i4),      intent(out)          :: status
        character(*),     intent(in), optional :: timestamp

        integer(i4) :: old_ship, rc
        real(wp)    :: heading, radius

        status = WORLD_ERROR

        if (ship < 1 .or. ship > size(world%ships)) return
        if (world%ships(ship)%owner_id <= 0 .or. world%ships(ship)%active) return

        if (len_trim(name) == 0 .or. len_trim(name) > CONST_NAME_LEN .or. time < 0_i8) return

        if (present(timestamp)) then
            if (len_trim(timestamp) > len(world%dayfiles(1)%time_on)) return
        end if

        ! Explicit draw order matches the original: radius followed by heading.
        radius  = CONST_SPAWN_RADIUS + CONST_SPAWN_WIDTH * prng_real()
        heading = CONST_TAU * prng_real()

        if (.not. world%has_gorns) then
            call gorn_init(world, time, rc)
            if (rc /= GORN_OK) return
        end if

        world%ships(ship)%motion = motion_type( &
            last_update  = time, &
            thrust_until = time, &
            turn_until   = time, &
            heading      = heading, &
            position     = radius * [ cos(heading), sin(heading) ] &
        )

        world%ships(ship)%name   = name
        world%ships(ship)%active = .true.

        world%dayfiles_head = modulo(world%dayfiles_head, size(world%dayfiles)) + 1

        old_ship = world%dayfiles(world%dayfiles_head)%ship

        if (old_ship >= 1 .and. old_ship <= size(world%ships)) then
            if (world%ships(old_ship)%dayfile_slot == world%dayfiles_head) world%ships(old_ship)%dayfile_slot = 0
        end if

        world%dayfiles(world%dayfiles_head) = dayfile_type(name=name, ship=ship)
        if (present(timestamp)) world%dayfiles(world%dayfiles_head)%time_on = timestamp

        world%ships(ship)%dayfile_slot = world%dayfiles_head

        status = WORLD_OK
    end subroutine world_admit

    pure subroutine world_dayfile_depart(world, ship, state, timestamp)
        type(world_type), intent(inout)        :: world
        integer(i4),      intent(in)           :: ship
        character(*),     intent(in)           :: state
        character(*),     intent(in), optional :: timestamp

        integer(i4) :: slot

        if (ship < 1 .or. ship > size(world%ships)) return
        if (len_trim(state) > len(world%dayfiles(1)%state)) return

        if (present(timestamp)) then
            if (len_trim(timestamp) > len(world%dayfiles(1)%time_off)) return
        end if

        slot = world%ships(ship)%dayfile_slot
        if (slot < 1 .or. slot > size(world%dayfiles)) return

        associate (dayfile => world%dayfiles(slot))
            if (dayfile%ship /= ship .or. dayfile%name /= world%ships(ship)%name) return

            dayfile%state        = state
            dayfile%kills        = world%ships(ship)%kills
            dayfile%pending_time = .not. present(timestamp)

            if (present(timestamp)) dayfile%time_off = timestamp
        end associate
    end subroutine world_dayfile_depart

    pure subroutine world_dayfile_defeats(world, hits)
        type(world_type),    intent(inout) :: world
        type(gorn_log_type), intent(in)    :: hits

        character(3) :: state
        integer(i4)  :: ship

        do ship = 1, size(world%ships)
            if (hits%defeated_by(ship) == 0) cycle
            write (state, '("DG", i1)') hits%defeated_by(ship)
            call world_dayfile_depart(world, ship, state)
        end do
    end subroutine world_dayfile_defeats

    pure subroutine world_dayfile_gorn(world, base, attacker, timestamp)
        type(world_type), intent(inout)        :: world
        integer(i4),      intent(in)           :: base
        integer(i4),      intent(in)           :: attacker
        character(*),     intent(in), optional :: timestamp

        character(3) :: state
        integer(i4)  :: old_ship

        if (base < 1 .or. base > size(world%gorns)) return
        if (attacker < 1 .or. attacker > size(world%ships)) return

        if (present(timestamp)) then
            if (len_trim(timestamp) > len(world%dayfiles(1)%time_off)) return
        end if

        if (attacker >= 10) then
            write (state, '("D", i2)') attacker
        else
            write (state, '("DD", i1)') attacker
        end if

        world%dayfiles_head = modulo(world%dayfiles_head, size(world%dayfiles)) + 1

        associate (dayfile => world%dayfiles(world%dayfiles_head))
            old_ship = dayfile%ship

            if (old_ship >= 1 .and. old_ship <= size(world%ships)) then
                if (world%ships(old_ship)%dayfile_slot == world%dayfiles_head) then
                    world%ships(old_ship)%dayfile_slot = 0
                end if
            end if

            dayfile = dayfile_type( &
                ship     = base + CONST_GORN_SHIP_OFFSET, &
                state    = state, &
                kills    = world%gorns(base)%kills, &
                terminal = GORN_TERMINAL, &
                user     = 'DMS****', &
                time_on  = ' UNKNOWN  ' &
            )

            dayfile%pending_time = .not. present(timestamp)
            if (present(timestamp)) dayfile%time_off = timestamp
        end associate
    end subroutine world_dayfile_gorn

    pure subroutine world_dayfile_time(world, timestamp)
        type(world_type), intent(inout) :: world
        character(*),     intent(in)    :: timestamp

        integer(i4) :: i

        if (len_trim(timestamp) > len(world%dayfiles(1)%time_off)) return

        do i = 1, size(world%dayfiles)
            associate (dayfile => world%dayfiles(i))
                if (.not. dayfile%pending_time) cycle

                dayfile%time_off     = timestamp
                dayfile%pending_time = .false.
            end associate
        end do
    end subroutine world_dayfile_time

    pure subroutine world_release(world, owner_id, status)
        !! Release by connection identity, never by a possibly recycled ship index.
        type(world_type), intent(inout) :: world
        integer(i4),      intent(in)    :: owner_id
        integer(i4),      intent(out)   :: status

        integer(i4) :: index

        status = WORLD_ERROR
        if (owner_id <= 0) return

        do index= 1, size(world%ships)
            associate (ship => world%ships(index))
                if (ship%owner_id /= owner_id) cycle

                ship   = ship_type()
                status = WORLD_OK

                return
            end associate
        end do
    end subroutine world_release

    pure subroutine world_reserve(world, owner_id, ship, status)
        !! The original reserves a slot before asking for NAME (00480–00530).
        type(world_type), intent(inout) :: world
        integer(i4),      intent(in)    :: owner_id
        integer(i4),      intent(out)   :: ship
        integer(i4),      intent(out)   :: status

        integer(i4) :: index

        ship   = 0
        status = WORLD_ERROR

        if (owner_id <= 0) return
        if (any(world%ships%owner_id == owner_id)) return

        status = WORLD_FULL

        do index = 1, size(world%ships)
            if (world%ships(index)%owner_id /= 0) cycle

            world%ships(index) = ship_type(owner_id=owner_id)

            ship   = index
            status = WORLD_OK

            return
        end do
    end subroutine world_reserve

    pure subroutine world_update(world, time, status, hits)
        !! One consistent observation time; failures leave every ship unchanged.
        type(world_type),    intent(inout)         :: world
        integer(i8),         intent(in)            :: time
        integer(i4),         intent(out)           :: status
        type(gorn_log_type), intent(out), optional :: hits

        integer(i4)         :: base, rc
        integer(i8)         :: step
        type(gorn_hit_type) :: hit
        type(gorn_log_type) :: log
        type(world_type) :: next

        status = WORLD_ERROR
        if (present(hits)) hits = gorn_log_type()
        if (time < 0_i8) return

        next = world
        log  = gorn_log_type()

        if (.not. any(next%ships%active)) then
            call advance_empty(next, time, rc)
            if (rc /= WORLD_OK) return

            world  = next
            status = WORLD_OK

            if (present(hits)) hits = log
            return
        end if

        do
            step = time

            do base = 1, size(next%gorns)
                if (.not. next%has_gorns) exit

                associate (gorn => next%gorns(base))
                    if (gorn%respawn_at >= 0_i8) then
                        if (gorn%respawn_at <= step) step = gorn%respawn_at
                    else if (gorn%attack_at >= 0_i8) then
                        if (gorn%attack_at <= step) step = gorn%attack_at
                    end if
                end associate
            end do

            call advance(next, step, rc)
            if (rc /= WORLD_OK) return

            do base = 1, size(next%gorns)
                if (.not. next%has_gorns) exit

                associate (gorn => next%gorns(base))
                    if (gorn%respawn_at >= 0_i8) cycle
                    if (gorn%attack_at /= step)  cycle

                    call gorn_fire(next, base, step, hit, rc)
                    if (rc /= GORN_OK) return

                    if (hit%target > 0) call gorn_log_add(log, hit)
                end associate
            end do

            if (step == time) exit

            if (.not. any(next%ships%active)) then
                call advance_empty(next, time, rc)
                if (rc /= WORLD_OK) return
                exit
            end if
        end do

        world  = next
        status = WORLD_OK

        if (present(hits)) hits = log
    end subroutine world_update

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    pure subroutine advance(world, time, status)
        type(world_type), intent(inout) :: world
        integer(i8),      intent(in)    :: time
        integer(i4),      intent(out)   :: status

        integer(i4) :: index, rc

        status = WORLD_ERROR

        do index = 1, size(world%ships)
            associate (ship => world%ships(index))
                if (.not. ship%active) cycle

                call resource_update(ship, time, rc)
                if (rc /= RESOURCE_OK) return

                call physics_update(ship%motion, time, rc)
                if (rc /= PHYSICS_OK) return

                ship%cooldown = int(max(0_i8, ship%cooldown_until - time) / CLOCK_TICKS_PER_SECOND, i4)
            end associate
        end do

        call gorn_update(world, time, rc)
        if (rc /= GORN_OK) return

        status = WORLD_OK
    end subroutine advance

    pure subroutine advance_empty(world, time, status)
        !! No ship can receive a phaser hit. Advances deadlines without replaying empty shots.
        type(world_type), intent(inout) :: world
        integer(i8),      intent(in)    :: time
        integer(i4),      intent(out)   :: status

        integer(i4) :: base
        integer(i8) :: interval, remaining

        call advance(world, time, status)
        if (status /= WORLD_OK) return

        interval = 45_i8 * CLOCK_TICKS_PER_SECOND

        do base = 1, size(world%gorns)
            associate (gorn => world%gorns(base))
                if (gorn%respawn_at >= 0_i8 .or. gorn%attack_at < 0_i8) cycle
                if (gorn%attack_at > time) cycle

                remaining = modulo(time - gorn%attack_at, interval)

                gorn%attack_at = -1_i8

                if (time <= huge(0_i8) - (interval - remaining)) then
                    gorn%attack_at = time + interval - remaining
                end if
            end associate
        end do
    end subroutine advance_empty
end module combat_world
