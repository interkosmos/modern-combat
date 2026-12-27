! Author:  Philipp Engel
! Licence: ISC
program main
    !! Server of Modern Combat IV.
    use :: combat
    implicit none (type, external)

    character(15)  :: address
    character(160) :: message
    integer(i4)    :: port, status
    integer(i8)    :: seed
    logical        :: has_seed, informational

    call parse_cli(address, port, seed, has_seed, informational, message)

    if (len_trim(message) /= 0) then
        call log_error(message)
        stop 2, quiet=.true.
    end if

    if (.not. informational) then
        call log_info('Modern Combat IV ' // CONST_VERSION)

        write (message, '("Configured endpoint ", a, ":", i0)') trim(address), port
        call log_info(message)

        if (has_seed) then
            write (message, '("Configured seed ", i0)') seed
            call log_info(message)
            call prng_init(status, seed)
        else
            call prng_init(status)
        end if

        if (status /= PRNG_OK) then
            call log_error('PRNG initialization failed')
            error stop 1, quiet=.true.
        end if

        call event_init(status)

        if (status /= EVENT_OK) then
            call log_error('libevent initialization failed')
            call event_destroy()
            error stop 1, quiet=.true.
        end if

        call session_run(address, port, status)

        call event_destroy()

        call log_info('Shutdown complete')

        if (status /= EVENT_OK) then
            call log_error('Server event loop failed')
            error stop 1, quiet=.true.
        end if
    end if
contains
    subroutine parse_cli(address, port, seed, has_seed, informational, message)
        character(*), intent(out) :: address
        integer(i4),  intent(out) :: port
        integer(i8),  intent(out) :: seed
        logical,      intent(out) :: has_seed
        logical,      intent(out) :: informational
        character(*), intent(out) :: message

        character(256) :: argument, value
        integer(i4)    :: argument_count, i, length, io_status
        integer(i8)    :: number
        logical        :: has_address, has_port, valid

        address       = CONST_DEFAULT_ADDRESS
        port          = CONST_DEFAULT_PORT
        informational = .false.
        message       = ''
        seed          = 0

        has_address = .false.
        has_port    = .false.
        has_seed    = .false.

        argument_count = command_argument_count()

        i = 1

        do while (i <= argument_count)
            call get_command_argument(i, argument, length, io_status)

            if (io_status /= 0 .or. length > len(argument)) then
                message = 'Cannot read option or option exceeds 256 characters'
                return
            end if

            if (length == 0 .or. length /= len_trim(argument)) then
                message = 'Options must be non-empty and contain no trailing whitespace'
                return
            end if

            select case (argument)
                case ('--help', '--version')
                    if (argument_count /= 1) then
                        message = '--help and --version must be used alone'
                        return
                    end if

                    informational = .true.

                    if (argument == '--version') then
                        write (*, '("Modern Combat ", a)') CONST_VERSION
                    else
                        write (*, '(a)') &
                            'Usage: combat-server [--address IPv4] [--port PORT] [--seed SEED]', &
                            '       combat-server --help | --version', &
                            'Defaults: --address 127.0.0.1 --port 4000', &
                            'PORT: decimal 1..65535; SEED: decimal 0..9223372036854775807.', &
                            'Options accept separate values and may occur once each.', &
                            'Listens until SIGINT or SIGTERM; STOP disconnects a client.', &
                            'Game commands: A B F G H I1 I2 I3 L M N P R S Z STOP.'
                    end if

                    return

                case ('--address', '--port', '--seed')
                    if (i == argument_count) then
                        message = 'Missing value for ' // trim(argument)
                        return
                    end if

                case default
                    message = 'Unknown option; use --help'
                    return
            end select

            i = i + 1

            call get_command_argument(i, value, length, io_status)

            if (io_status /= 0 .or. length > len(value)) then
                message = 'Cannot read option value or value exceeds 256 characters'
                return
            end if

            if (length == 0 .or. length /= len_trim(value)) then
                message = 'Option values must be nonempty and contain no trailing whitespace'
                return
            end if

            select case (argument)
                case ('--address')
                    if (has_address) then
                        message = 'Duplicate --address option'
                        return
                    end if

                    if (.not. valid_ipv4(value(:length))) then
                        message = '--address requires a numeric IPv4 address (at most 15 characters)'
                        return
                    end if

                    address = value(:length)
                    has_address = .true.

                case ('--port')
                    if (has_port) then
                        message = 'Duplicate --port option'
                        return
                    end if

                    call parse_unsigned(value(:length), 65535_i8, number, valid)

                    if (.not. valid .or. number == 0) then
                        message = '--port requires a decimal integer from 1 to 65535'
                        return
                    end if

                    port = int(number, i4)
                    has_port = .true.

                case ('--seed')
                    if (has_seed) then
                        message = 'Duplicate --seed option'
                        return
                    end if

                    call parse_unsigned(value(:length), huge(seed), number, valid)

                    if (.not. valid) then
                        message = '--seed requires a decimal integer from 0 to 9223372036854775807'
                        return
                    end if

                    seed = number
                    has_seed = .true.
            end select

            i = i + 1
        end do
    end subroutine parse_cli

    pure subroutine parse_unsigned(text, limit, number, valid)
        character(*), intent(in)  :: text
        integer(i8),  intent(in)  :: limit
        integer(i8),  intent(out) :: number
        logical,      intent(out) :: valid

        integer(i4) :: i
        integer(i8) :: digit

        number = 0_i8
        valid  = .false.

        if (len(text) == 0) return

        do i = 1, len(text)
            digit = int(iachar(text(i:i)) - iachar('0'), i8)

            if (digit < 0 .or. digit > 9) return
            if (number > (limit - digit) / 10) return

            number = 10 * number + digit
        end do

        valid = .true.
    end subroutine parse_unsigned

    pure logical function valid_ipv4(text) result(valid)
        character(*), intent(in) :: text

        integer(i4) :: first, index, parts, width
        integer(i8) :: octet
        logical     :: parsed

        valid = .false.

        if (len(text) < 7 .or. len(text) > 15) return

        first = 1
        parts = 0

        do index = 1, len(text) + 1
            if (index <= len(text)) then
                if (text(index:index) /= '.') cycle
            end if

            width = index - first
            if (width < 1 .or. width > 3) return

            ! Reject ambiguous octal-looking addresses before adding a listener.
            if (width > 1 .and. text(first:first) == '0') return

            call parse_unsigned(text(first:index - 1), 255_i8, octet, parsed)

            if (.not. parsed) return

            parts = parts + 1
            first = index + 1
        end do

        valid = (parts == 4)
    end function valid_ipv4
end program main
