! Author:  Philipp Engel
! Licence: ISC
module combat_event
    use, intrinsic :: iso_c_binding
    use :: combat_kind
    use :: combat_log
    implicit none (type, external)
    private

    ! Public parameters.
    integer(i4), parameter, public :: EVENT_OK                  = 0
    integer(i4), parameter, public :: EVENT_ALREADY_INITIALIZED = 1
    integer(i4), parameter, public :: EVENT_INIT_FAILED         = 2
    integer(i4), parameter, public :: EVENT_INVALID             = 3
    integer(i4), parameter, public :: EVENT_IO_ERROR            = 4
    integer(i4), parameter, public :: EVENT_BACKPRESSURE        = 5
    integer(i4), parameter, public :: EVENT_PEER_CLOSED         = 6
    integer(i4), parameter, public :: EVENT_PROTOCOL_ERROR      = 7
    integer(i4), parameter, public :: EVENT_ADMIN_CLOSED        = 8

    integer(i4), parameter, public :: EVENT_MAX_CONNECTIONS = 16
    integer(i4), parameter, public :: EVENT_MAX_LINE        = 256
    integer(i4), parameter, public :: EVENT_MAX_OUTPUT      = 16384

    ! Private parameters.
    integer(c_int), parameter :: BEV_OPT_CLOSE_ON_FREE = 1 !! enum bufferevent_options

    integer(c_short), parameter :: BEV_EVENT_EOF     = 16_c_short
    integer(c_short), parameter :: BEV_EVENT_ERROR   = 32_c_short
    integer(c_short), parameter :: BEV_EVENT_TIMEOUT = 64_c_short

    integer(c_short), parameter :: EV_READ    =  2_c_short
    integer(c_short), parameter :: EV_WRITE   =  4_c_short
    integer(c_short), parameter :: EV_SIGNAL  =  8_c_short
    integer(c_short), parameter :: EV_PERSIST = 16_c_short

    integer(c_int), parameter :: LISTENER_FLAGS = 14 ! Close on free/exec, reusable.

    ! Signals; same on Linux, FreeBSD, macOS, ...
    integer(c_int), parameter :: SIGINT  =  2
    integer(c_int), parameter :: SIGPIPE = 13
    integer(c_int), parameter :: SIGTERM = 15

    ! Private derived types.
    type :: connection_type
        type(c_ptr)               :: bev     = c_null_ptr
        type(c_ptr)               :: timeout = c_null_ptr
        character(EVENT_MAX_LINE) :: line    = ''
        integer(i4)               :: id      = 0
        integer(i4)               :: length  = 0
        integer(i4)               :: reason  = EVENT_OK
        logical                   :: closing = .false.
        logical                   :: cr      = .false.
        logical                   :: force   = .false.
    end type connection_type

    type, bind(c) :: c_timeval_type
#ifdef COMBAT_EVENT_TIMEVAL_TIME64
        !! Optional ILP32 ABI with 64-bit time_t and 32-bit suseconds_t.
        integer(c_int64_t) :: seconds   = 0_c_int64_t
#else
        !! LP64 default or optional ILP32 ABI with two C-long fields.
        integer(c_long) :: seconds      = 0_c_long
#endif
        integer(c_long) :: microseconds = 0_c_long
    end type c_timeval_type

    ! Private module variables.
    type(c_ptr), save :: base          = c_null_ptr
    type(c_ptr), save :: cleanup_event = c_null_ptr

    integer(c_int), target, save :: contexts(EVENT_MAX_CONNECTIONS)
    type(connection_type),  save :: connections(EVENT_MAX_CONNECTIONS)

    integer(i4), save :: next_id    = 0
    integer(i4), save :: run_status = EVENT_OK
    logical,     save :: running    = .false.
    logical,     save :: stopping   = .false.
    type(c_ptr), save :: listener   = c_null_ptr
    type(c_ptr), save :: signals(3) = c_null_ptr

    ! Private procedure pointers.
    procedure(connect_handler),    pointer, save :: on_connect    => null()
    procedure(disconnect_handler), pointer, save :: on_disconnect => null()
    procedure(input_handler),      pointer, save :: on_input      => null()

    ! Public procedures.
    public :: event_destroy
    public :: event_disconnect
    public :: event_init
    public :: event_run
    public :: event_send_text
    public :: event_shutdown

    ! Private abstract interfaces.
    private :: connect_handler
    private :: disconnect_handler
    private :: input_handler

    private :: c_accept_callback
    private :: c_buffer_callback
    private :: c_event_callback
    private :: c_listen_callback
    private :: c_socket_callback

    ! Private ISO C binding interfaces.
    private :: c_bufferevent_disable
    private :: c_bufferevent_enable
    private :: c_bufferevent_free
    private :: c_bufferevent_get_input
    private :: c_bufferevent_get_output
    private :: c_bufferevent_setcb
    private :: c_bufferevent_setwatermark
    private :: c_bufferevent_socket_new
    private :: c_bufferevent_write
    private :: c_evbuffer_get_length
    private :: c_evbuffer_remove
    private :: c_evconnlistener_free
    private :: c_evconnlistener_new_bind
    private :: c_evconnlistener_set_error_cb
    private :: c_event_active
    private :: c_event_add
    private :: c_event_base_dispatch
    private :: c_event_base_free
    private :: c_event_base_loopbreak
    private :: c_event_base_new
    private :: c_event_free
    private :: c_event_new
    private :: c_evutil_closesocket
    private :: c_evutil_parse_sockaddr_port

    ! Private procedures.
    private :: begin_close
    private :: find_connection
    private :: release_connection
    private :: release_run

    ! Private callbacks.
    private :: accept_callback
    private :: cleanup_callback
    private :: listen_callback
    private :: read_callback
    private :: signal_callback
    private :: socket_callback
    private :: timeout_callback
    private :: write_callback

    ! Private abstract interfaces.
    abstract interface
        subroutine connect_handler(id)
            import :: i4
            implicit none (type, external)
            integer(i4), intent(in) :: id
        end subroutine connect_handler

        subroutine disconnect_handler(id, reason)
            import :: i4
            implicit none (type, external)
            integer(i4), intent(in) :: id
            integer(i4), intent(in) :: reason
        end subroutine disconnect_handler

        subroutine input_handler(id, line)
            import :: i4
            implicit none (type, external)
            integer(i4),  intent(in) :: id
            character(*), intent(in) :: line
        end subroutine input_handler
    end interface

    abstract interface
        subroutine c_accept_callback(lev, fd, address, length, argument) bind(c)
            import :: c_int, c_ptr
            implicit none (type, external)
            type(c_ptr),    intent(in), value :: lev
            type(c_ptr),    intent(in), value :: address
            type(c_ptr),    intent(in), value :: argument
            integer(c_int), intent(in), value :: fd
            integer(c_int), intent(in), value :: length
        end subroutine c_accept_callback

        subroutine c_buffer_callback(bev, argument) bind(c)
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: bev
            type(c_ptr), intent(in), value :: argument
        end subroutine c_buffer_callback

        subroutine c_event_callback(fd, flags, argument) bind(c)
            import :: c_int, c_ptr, c_short
            implicit none (type, external)
            integer(c_int),   intent(in), value :: fd
            integer(c_short), intent(in), value :: flags
            type(c_ptr),      intent(in), value :: argument
        end subroutine c_event_callback

        subroutine c_listen_callback(lev, argument) bind(c)
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: lev
            type(c_ptr), intent(in), value :: argument
        end subroutine c_listen_callback

        subroutine c_socket_callback(bev, flags, argument) bind(c)
            import :: c_ptr, c_short
            implicit none (type, external)
            type(c_ptr),      intent(in), value :: bev
            type(c_ptr),      intent(in), value :: argument
            integer(c_short), intent(in), value :: flags
        end subroutine c_socket_callback
    end interface

    ! Private ISO C binding interfaces.
    interface
        function c_bufferevent_disable(bufev, event) bind(c, name='bufferevent_disable')
            import :: c_int, c_ptr, c_short
            implicit none (type, external)
            type(c_ptr),      intent(in), value :: bufev
            integer(c_short), intent(in), value :: event
            integer(c_int)                      :: c_bufferevent_disable
        end function c_bufferevent_disable

        function c_bufferevent_enable(bufev, event) bind(c, name='bufferevent_enable')
            import :: c_int, c_ptr, c_short
            implicit none (type, external)
            type(c_ptr),      intent(in), value :: bufev
            integer(c_short), intent(in), value :: event
            integer(c_int)                      :: c_bufferevent_enable
        end function c_bufferevent_enable

        subroutine c_bufferevent_free(bufev) bind(c, name='bufferevent_free')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: bufev
        end subroutine c_bufferevent_free

        function c_bufferevent_get_input(bufev) bind(c, name='bufferevent_get_input')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: bufev
            type(c_ptr)                    :: c_bufferevent_get_input
        end function c_bufferevent_get_input

        function c_bufferevent_get_output(bufev) bind(c, name='bufferevent_get_output')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: bufev
            type(c_ptr)                    :: c_bufferevent_get_output
        end function c_bufferevent_get_output

        subroutine c_bufferevent_setcb(bufev, readcb, writecb, eventcb, cbarg) bind(c, name='bufferevent_setcb')
            import :: c_ptr, c_buffer_callback, c_socket_callback
            implicit none (type, external)
            type(c_ptr), intent(in), value        :: bufev
            procedure(c_buffer_callback), bind(c) :: readcb
            procedure(c_buffer_callback), bind(c) :: writecb
            procedure(c_socket_callback), bind(c) :: eventcb
            type(c_ptr), intent(in), value        :: cbarg
        end subroutine c_bufferevent_setcb

        subroutine c_bufferevent_setwatermark(bufev, events, lowmark, highmark) bind(c, name='bufferevent_setwatermark')
            import :: c_ptr, c_short, c_size_t
            implicit none (type, external)
            type(c_ptr),       intent(in), value :: bufev
            integer(c_short),  intent(in), value :: events
            integer(c_size_t), intent(in), value :: lowmark
            integer(c_size_t), intent(in), value :: highmark
        end subroutine c_bufferevent_setwatermark

        function c_bufferevent_socket_new(base, fd, options) bind(c, name='bufferevent_socket_new')
            import :: c_int, c_ptr
            implicit none (type, external)
            type(c_ptr),    intent(in), value :: base
            integer(c_int), intent(in), value :: fd
            integer(c_int), intent(in), value :: options
            type(c_ptr)                       :: c_bufferevent_socket_new
        end function c_bufferevent_socket_new

        function c_bufferevent_write(bufev, data, size) bind(c, name='bufferevent_write')
            import :: c_int, c_ptr, c_size_t
            implicit none (type, external)
            type(c_ptr),       intent(in), value :: bufev
            type(c_ptr),       intent(in), value :: data
            integer(c_size_t), intent(in), value :: size
            integer(c_int)                       :: c_bufferevent_write
        end function c_bufferevent_write

        function c_evbuffer_get_length(buf) bind(c, name='evbuffer_get_length')
            import :: c_ptr, c_size_t
            implicit none (type, external)
            type(c_ptr), intent(in), value :: buf
            integer(c_size_t)              :: c_evbuffer_get_length
        end function c_evbuffer_get_length

        function c_evbuffer_remove(buf, data, datlen) bind(c, name='evbuffer_remove')
            import :: c_int, c_ptr, c_size_t
            implicit none (type, external)
            type(c_ptr),       intent(in), value :: buf
            type(c_ptr),       intent(in), value :: data
            integer(c_size_t), intent(in), value :: datlen
            integer(c_int)                       :: c_evbuffer_remove
        end function c_evbuffer_remove

        subroutine c_event_active(ev, res, ncalls) bind(c, name='event_active')
            import :: c_int, c_ptr, c_short
            implicit none (type, external)
            type(c_ptr),      intent(in), value :: ev
            integer(c_int),   intent(in), value :: res
            integer(c_short), intent(in), value :: ncalls
        end subroutine c_event_active

        function c_event_add(ev, timeout) bind(c, name='event_add')
            import :: c_int, c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: ev
            type(c_ptr), intent(in), value :: timeout
            integer(c_int)                 :: c_event_add
        end function c_event_add

        function c_event_base_dispatch(base) bind(c, name='event_base_dispatch')
            import :: c_int, c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: base
            integer(c_int)                 :: c_event_base_dispatch
        end function c_event_base_dispatch

        subroutine c_event_base_free(base) bind(c, name='event_base_free')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: base
        end subroutine c_event_base_free

        function c_event_base_loopbreak(eb) bind(c, name='event_base_loopbreak')
            import :: c_int, c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: eb
            integer(c_int)                 :: c_event_base_loopbreak
        end function c_event_base_loopbreak

        function c_event_base_new() bind(c, name='event_base_new')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr) :: c_event_base_new
        end function c_event_base_new

        subroutine c_event_free(ev) bind(c, name='event_free')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: ev
        end subroutine c_event_free

        function c_event_new(base, fd, events, callback, callback_arg) bind(c, name='event_new')
            import :: c_event_callback, c_int, c_ptr, c_short
            implicit none (type, external)
            type(c_ptr),      intent(in), value  :: base
            integer(c_int),   intent(in), value  :: fd
            integer(c_short), intent(in), value  :: events
            procedure(c_event_callback), bind(c) :: callback
            type(c_ptr),      intent(in), value  :: callback_arg
            type(c_ptr)                          :: c_event_new
        end function c_event_new

        subroutine c_evconnlistener_free(lev) bind(c, name='evconnlistener_free')
            import :: c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value :: lev
        end subroutine c_evconnlistener_free

        function c_evconnlistener_new_bind(base, cb, ptr, flags, backlog, sa, socklen) bind(c, name='evconnlistener_new_bind')
            import :: c_accept_callback, c_int, c_ptr
            implicit none (type, external)
            type(c_ptr),    intent(in), value     :: base
            procedure(c_accept_callback), bind(c) :: cb
            type(c_ptr),    intent(in), value     :: ptr
            integer(c_int), intent(in), value     :: flags
            integer(c_int), intent(in), value     :: backlog
            type(c_ptr),    intent(in), value     :: sa
            integer(c_int), intent(in), value     :: socklen
            type(c_ptr)                           :: c_evconnlistener_new_bind
        end function c_evconnlistener_new_bind

        subroutine c_evconnlistener_set_error_cb(lev, errorcb) bind(c, name='evconnlistener_set_error_cb')
            import :: c_listen_callback, c_ptr
            implicit none (type, external)
            type(c_ptr), intent(in), value        :: lev
            procedure(c_listen_callback), bind(c) :: errorcb
        end subroutine c_evconnlistener_set_error_cb

        function c_evutil_closesocket(sock) bind(c, name='evutil_closesocket')
            import :: c_int
            implicit none (type, external)
            integer(c_int), intent(in), value :: sock
            integer(c_int)                    :: c_evutil_closesocket
        end function c_evutil_closesocket

        function c_evutil_parse_sockaddr_port(str, out, outlen) bind(c, name='evutil_parse_sockaddr_port')
            import :: c_char, c_int, c_ptr
            implicit none (type, external)
            character(kind=c_char), intent(in)        :: str(*)
            type(c_ptr),            intent(in), value :: out
            integer(c_int),         intent(inout)     :: outlen
            integer(c_int)                            :: c_evutil_parse_sockaddr_port
        end function c_evutil_parse_sockaddr_port
    end interface
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    subroutine event_destroy()
        !! During dispatch, request orderly shutdown; destruction follows event_run.
        if (running) then
            call event_shutdown()
            return
        end if

        call release_run()

        if (c_associated(base)) call c_event_base_free(base)
        base = c_null_ptr
    end subroutine event_destroy

    subroutine event_disconnect(id, status)
        !! Drain queued output for at most two seconds, then release the connection.
        integer(i4), intent(in)  :: id
        integer(i4), intent(out) :: status

        integer(i4) :: slot

        status = EVENT_INVALID
        slot   = find_connection(id)

        if (slot == 0) return
        call begin_close(slot, EVENT_OK, .false.)
        status = EVENT_OK
    end subroutine event_disconnect

    subroutine event_init(status)
        integer(i4), intent(out) :: status

        status = EVENT_ALREADY_INITIALIZED
        if (c_associated(base)) return

        status = EVENT_INIT_FAILED

        ! POSIX socket descriptors are C int; LP64 is the default ABI.
        if (c_sizeof(0_c_int) /= 4 .or. c_sizeof(0_c_short) /= 2) return

#ifdef COMBAT_EVENT_ILP32
        if (c_sizeof(c_null_ptr) /= 4 .or. c_sizeof(0_c_long) /= 4) return
#ifdef COMBAT_EVENT_TIMEVAL_TIME64
        if (c_sizeof(0_c_int64_t) /= 8) return
#endif
#else
        if (c_sizeof(c_null_ptr) /= 8 .or. c_sizeof(0_c_long) /= 8) return
#endif

        base = c_event_base_new()
        if (c_associated(base)) status = EVENT_OK
    end subroutine event_init

    subroutine event_run(address, port, connected, input, disconnected, status)
        !! Callback targets are retained only until this blocking call returns.
        character(*), intent(in)      :: address
        integer(i4),  intent(in)      :: port
        procedure(connect_handler)    :: connected
        procedure(input_handler)      :: input
        procedure(disconnect_handler) :: disconnected
        integer(i4),  intent(out)     :: status

        integer(c_long), target :: socket_address(32)

        character(32)          :: endpoint
        character(kind=c_char) :: c_endpoint(33)
        integer(i4)            :: address_length, i, rc

        status = EVENT_INVALID

        if (.not. c_associated(base) .or. running) return
        if (len_trim(address) < 7 .or. len_trim(address) > 15) return
        if (verify(trim(address), '0123456789.') /= 0) return
        if (port < 1 .or. port > 65535) return

        write (endpoint, '(a, ":", i0)') trim(address), port
        c_endpoint = c_null_char

        do i = 1, len_trim(endpoint)
            c_endpoint(i) = endpoint(i:i)
        end do

        address_length = int(c_sizeof(socket_address), c_int)

        rc = c_evutil_parse_sockaddr_port(c_endpoint, c_loc(socket_address), address_length)
        if (rc /= 0) return

        status     = EVENT_IO_ERROR
        stopping   = .false.
        run_status = EVENT_OK

        cleanup_event = c_event_new(base, -1_c_int, 0_c_short, cleanup_callback, c_null_ptr)

        signals(1) = c_event_new(base, SIGINT,  ior(EV_SIGNAL, EV_PERSIST), signal_callback, c_null_ptr)
        signals(2) = c_event_new(base, SIGTERM, ior(EV_SIGNAL, EV_PERSIST), signal_callback, c_null_ptr)
        signals(3) = c_event_new(base, SIGPIPE, ior(EV_SIGNAL, EV_PERSIST), signal_callback, c_null_ptr)

        if (.not. c_associated(cleanup_event) .or. &
            .not. c_associated(signals(1))    .or. &
            .not. c_associated(signals(2))    .or. &
            .not. c_associated(signals(3))) then

            call release_run()
            return
        end if

        do i = 1, size(signals)
            rc = c_event_add(signals(i), c_null_ptr)

            if (rc /= 0) then
                call release_run()
                return
            end if
        end do

        listener = c_evconnlistener_new_bind(base, accept_callback, c_null_ptr, LISTENER_FLAGS, -1_c_int, c_loc(socket_address), address_length)

        if (.not. c_associated(listener)) then
            call log_error('Cannot bind listener at ' // endpoint)
            call release_run()
            return
        end if

        call c_evconnlistener_set_error_cb(listener, listen_callback)

        on_connect    => connected
        on_input      => input
        on_disconnect => disconnected

        running = .true.
        call log_info('Listening on ' // endpoint)

        rc = c_event_base_dispatch(base)
        if (rc /= 0) run_status = EVENT_IO_ERROR

        status = run_status
        call release_run()

        running = .false.
    end subroutine event_run

    subroutine event_send_text(id, text, status)
        !! Send exactly len(text) bytes; callers choose padding and LF explicitly.
        integer(i4),  intent(in)  :: id
        character(*), intent(in)  :: text
        integer(i4),  intent(out) :: status

        character(kind=c_char), target :: bytes(EVENT_MAX_OUTPUT)

        integer(i4)       :: i, rc, slot
        integer(c_size_t) :: queued

        status = EVENT_INVALID

        slot= find_connection(id)
        if (slot == 0) return

        associate (connection => connections(slot))
            if (connection%closing .or. .not. running) return

            status = EVENT_BACKPRESSURE
            queued = c_evbuffer_get_length(c_bufferevent_get_output(connection%bev))

            if (len(text) > EVENT_MAX_OUTPUT) then
                call begin_close(slot, EVENT_BACKPRESSURE, .true.)
                return
            end if

            if (queued > int(EVENT_MAX_OUTPUT - len(text), c_size_t)) then
                call begin_close(slot, EVENT_BACKPRESSURE, .true.)
                return
            end if

            do i = 1, len(text)
                bytes(i) = char(iachar(text(i:i)), c_char)
            end do

            status = EVENT_OK
            if (len(text) == 0) return

            rc = c_bufferevent_write(connection%bev, c_loc(bytes), int(len(text), c_size_t))

            if (rc /= 0) then
                status = EVENT_IO_ERROR
                call begin_close(slot, EVENT_IO_ERROR, .true.)
            end if
        end associate
    end subroutine event_send_text

    subroutine event_shutdown()
        !! Called from ordinary code or a deferred Libevent signal callback only.
        integer(i4) :: i, status

        if (.not. running .or. stopping) return

        stopping = .true.
        call log_info('Shutdown requested')

        if (c_associated(listener)) call c_evconnlistener_free(listener)
        listener = c_null_ptr

        do i = 1, EVENT_MAX_CONNECTIONS
            associate (connection => connections(i))
                if (connection%id == 0) cycle
                if (.not. connection%closing) call event_send_text(connection%id, 'SERVER SHUTTING DOWN.' // achar(10), status)
                call begin_close(i, EVENT_ADMIN_CLOSED, .false.)
            end associate
        end do

        call c_event_active(cleanup_event, 0_c_int, 0_c_short)
    end subroutine event_shutdown

    ! **************************************************************************
    ! PRIVATE PROCEDURES
    ! **************************************************************************
    subroutine begin_close(slot, reason, force)
        integer(i4), intent(in) :: slot
        integer(i4), intent(in) :: reason
        logical,     intent(in) :: force

        integer(i4)                  :: rc
        type(c_timeval_type), target :: timeout

        associate (connection => connections(slot))
            if (.not. connection%closing) then
                connection%closing = .true.
                connection%reason  = reason

                rc = c_bufferevent_disable(connection%bev, EV_READ)
                if (rc /= 0) connection%force = .true.

                timeout%seconds      = 2
                timeout%microseconds = 0

                rc = c_event_add(connection%timeout, c_loc(timeout))
                if (rc /= 0) connection%force = .true.
            end if

            if (reason == EVENT_ADMIN_CLOSED) connection%reason = EVENT_ADMIN_CLOSED
            connection%force = (connection%force .or. force)

            call c_event_active(cleanup_event, 0_c_int, 0_c_short)
        end associate
    end subroutine begin_close

    integer(i4) function find_connection(id) result(slot)
        integer(i4), intent(in) :: id

        slot = 0
        if (id <= 0) return

        do slot = 1, EVENT_MAX_CONNECTIONS
            if (connections(slot)%id == id) return
        end do

        slot = 0
    end function find_connection

    subroutine release_connection(slot)
        integer(i4), intent(in) :: slot

        character(80) :: message
        integer(i4)   :: id, reason

        associate (connection => connections(slot))
            id     = connection%id
            reason = connection%reason

            call c_event_free(connection%timeout)
            call c_bufferevent_free(connection%bev)

            connection = connection_type()
        end associate

        write (message, '("Connection ", i0, " closed; reason ", i0)') id, reason

        if (reason == EVENT_IO_ERROR .or. reason == EVENT_BACKPRESSURE) then
            call log_error(message)
        else
            call log_info(message)
        end if

        if (associated(on_disconnect)) call on_disconnect(id, reason)
    end subroutine release_connection

    subroutine release_run()
        integer(i4) :: i

        if (c_associated(listener)) call c_evconnlistener_free(listener)

        listener = c_null_ptr

        do i = 1, EVENT_MAX_CONNECTIONS
            associate (connection => connections(i))
                if (connection%id == 0) cycle
                connection%reason = EVENT_ADMIN_CLOSED
                call release_connection(i)
            end associate
        end do

        do i = 1, size(signals)
            if (c_associated(signals(i))) call c_event_free(signals(i))
        end do

        signals = c_null_ptr

        if (c_associated(cleanup_event)) call c_event_free(cleanup_event)
        cleanup_event = c_null_ptr

        nullify (on_connect, on_input, on_disconnect)
    end subroutine release_run

    ! **************************************************************************
    ! CALLBACKS
    ! **************************************************************************
    subroutine accept_callback(lev, fd, address, length, argument) bind(c, name='')
        type(c_ptr),    intent(in), value :: lev
        type(c_ptr),    intent(in), value :: address
        type(c_ptr),    intent(in), value :: argument
        integer(c_int), intent(in), value :: fd
        integer(c_int), intent(in), value :: length

        character(80) :: message
        integer(i4)   :: rc, slot

        ! The peer address is deliberately not treated as an authenticated identity.
        if (.not. c_associated(lev, listener) .or. .not. c_associated(address) .or. length <= 0 .or. c_associated(argument)) then
            rc = c_evutil_closesocket(fd)
            if (rc /= 0) call log_error('Rejected socket close failed')
            return
        end if

        do slot = 1, EVENT_MAX_CONNECTIONS
            if (connections(slot)%id == 0) exit
        end do

        if (slot > EVENT_MAX_CONNECTIONS .or. stopping .or. next_id == huge(next_id)) then
            rc = c_evutil_closesocket(fd)
            if (rc /= 0) call log_error('Rejected socket close failed')
            call log_info('Connection rejected: no admission slot')
            return
        end if

        associate (connection => connections(slot), context => contexts(slot))
            connection%bev = c_bufferevent_socket_new(base, fd, BEV_OPT_CLOSE_ON_FREE)

            if (.not. c_associated(connection%bev)) then
                rc = c_evutil_closesocket(fd)
                if (rc /= 0) call log_error('Rejected socket close failed')
                call log_error('Connection buffer allocation failed')
                return
            end if

            context = slot
            connection%timeout = c_event_new(base, -1_c_int, 0_c_short, timeout_callback, c_loc(context))

            if (.not. c_associated(connection%timeout)) then
                call c_bufferevent_free(connection%bev)
                connection = connection_type()
                call log_error('Connection timer allocation failed')
                return
            end if

            next_id = next_id + 1
            connection%id = next_id

            call c_bufferevent_setcb(connection%bev, read_callback, write_callback, socket_callback, c_loc(context))
            call c_bufferevent_setwatermark(connection%bev, EV_READ, 0_c_size_t, 512_c_size_t)

            rc = c_bufferevent_enable(connection%bev, ior(EV_READ, EV_WRITE))

            write (message, '("Connection ", i0, " opened")') next_id
            call log_info(message)

            ! Every admitted ID receives one connect and one disconnect callback.
            call on_connect(next_id)
            if (rc /= 0) call begin_close(slot, EVENT_IO_ERROR, .true.)

        end associate
    end subroutine accept_callback

    subroutine cleanup_callback(fd, flags, argument) bind(c, name='')
        integer(c_int),   intent(in), value :: fd
        integer(c_short), intent(in), value :: flags
        type(c_ptr),      intent(in), value :: argument

        integer(i4)       :: rc, slot
        integer(c_size_t) :: queued

        if (fd /= -1 .or. flags /= 0 .or. c_associated(argument)) return

        do slot = 1, EVENT_MAX_CONNECTIONS
            associate (connection => connections(slot))
                if (.not. connection%closing) cycle
                queued = c_evbuffer_get_length(c_bufferevent_get_output(connection%bev))

                if (connection%force .or. queued == 0) then
                    call release_connection(slot)
                end if
            end associate
        end do

        if (stopping .and. all(CONNECTIONS%id == 0)) then
            rc = c_event_base_loopbreak(base)

            if (rc /= 0) then
                run_status = EVENT_IO_ERROR
                call log_error('Event loop break failed')
            end if
        end if
    end subroutine cleanup_callback

    subroutine listen_callback(lev, argument) bind(c, name='')
        type(c_ptr), intent(in), value :: lev
        type(c_ptr), intent(in), value :: argument

        if (.not. c_associated(lev, listener) .or. c_associated(argument)) return
        call log_error('Listener failed')

        run_status = EVENT_IO_ERROR
        call event_shutdown()
    end subroutine listen_callback

    subroutine read_callback(bev, argument) bind(c, name='')
        type(c_ptr), intent(in), value :: bev
        type(c_ptr), intent(in), value :: argument

        character(kind=c_char), target  :: bytes(512)
        integer(c_int),         pointer :: context

        integer(i4) :: code, count, i, slot, status
        logical     :: invalid

        call c_f_pointer(argument, context)

        slot = context

        associate (connection => connections(slot))
            if (.not. c_associated(bev, connection%bev) .or. connection%closing) return
            count = c_evbuffer_remove(c_bufferevent_get_input(bev), c_loc(bytes), int(size(bytes), c_size_t))

            if (count < 0) then
                call begin_close(slot, EVENT_IO_ERROR, .true.)
                return
            end if

            do i = 1, count
                if (connection%closing .or. stopping) exit

                code    = iachar(bytes(i))
                invalid = .false.

                if (connection%cr .and. code /= 10) then
                    invalid = .true.
                else if (code == 10) then
                    call on_input(connection%id, connection%line(:connection%length))

                    connection%length = 0
                    connection%cr     = .false.
                else if (code == 13) then
                    connection%cr = .true.
                else if (code < 32 .or. code > 126 .or. connection%length == EVENT_MAX_LINE) then
                    invalid = .true.
                else
                    connection%length = connection%length + 1
                    connection%line(connection%length:connection%length) = achar(code)
                end if

                if (invalid) then
                    call event_send_text(connection%id, 'INVALID OR OVERLONG INPUT; CLOSING.' // achar(10), status)
                    call begin_close(slot, EVENT_PROTOCOL_ERROR, .false.)
                    exit
                end if
            end do
        end associate
    end subroutine read_callback

    subroutine signal_callback(fd, flags, argument) bind(c, name='')
        integer(c_int),   intent(in), value :: fd
        integer(c_short), intent(in), value :: flags
        type(c_ptr),      intent(in), value :: argument

        ! Capture SIGPIPE through libevent too. The socket error callback isolates EPIPE.
        if (fd == SIGPIPE) return
        if (fd /= SIGINT .and. fd /= SIGTERM) return
        if (iand(flags, EV_SIGNAL) == 0 .or. c_associated(argument)) return
        call event_shutdown()
    end subroutine signal_callback

    subroutine socket_callback(bev, flags, argument) bind(c, name='')
        type(c_ptr),      intent(in), value :: bev
        type(c_ptr),      intent(in), value :: argument
        integer(c_short), intent(in), value :: flags

        integer(c_int), pointer :: context

        call c_f_pointer(argument, context)
        if (.not. c_associated(bev, connections(context)%bev)) return

        if (iand(flags, ior(BEV_EVENT_ERROR, BEV_EVENT_TIMEOUT)) /= 0) then
            call begin_close(context, EVENT_IO_ERROR, .true.)
        else if (iand(flags, BEV_EVENT_EOF) /= 0) then
            call begin_close(context, EVENT_PEER_CLOSED, .false.)
        end if
    end subroutine socket_callback

    subroutine timeout_callback(fd, flags, argument) bind(c, name='')
        integer(c_int),   intent(in), value :: fd
        integer(c_short), intent(in), value :: flags
        type(c_ptr),      intent(in), value :: argument

        integer(c_int), pointer :: context

        if (fd /= -1 .or. flags == 0) return
        call c_f_pointer(argument, context)
        connections(context)%force = .true.
        call c_event_active(cleanup_event, 0_c_int, 0_c_short)
    end subroutine timeout_callback

    subroutine write_callback(bev, argument) bind(c, name='')
        type(c_ptr), intent(in), value :: bev
        type(c_ptr), intent(in), value :: argument

        integer(c_int), pointer :: context

        call c_f_pointer(argument, context)
        if (.not. c_associated(bev, connections(context)%bev)) return
        if (connections(context)%closing) call c_event_active(cleanup_event, 0_c_int, 0_c_short)
    end subroutine write_callback
end module combat_event
