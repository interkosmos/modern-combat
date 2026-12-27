! Author:  Philipp Engel
! Licence: ISC
module combat
    !! Driver library for Modern Combat IV.
    use :: combat_clock
    use :: combat_command
    use :: combat_const
    use :: combat_event
    use :: combat_gorn
    use :: combat_kind
    use :: combat_log
    use :: combat_physics
    use :: combat_prng
    use :: combat_resource
    use :: combat_report
    use :: combat_session
    use :: combat_string
    use :: combat_type
    use :: combat_weapon
    use :: combat_world
    implicit none (type, external)
    public
end module combat
