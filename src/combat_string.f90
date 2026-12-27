! Author:  Philipp Engel
! Licence: ISC
module combat_string
    use :: combat_kind
    implicit none (type, external)
    private

    public :: string_uppercase
contains
    ! **************************************************************************
    ! PUBLIC PROCEDURES
    ! **************************************************************************
    pure function string_uppercase(text) result(value)
        character(*), intent(in) :: text
        character(len(text))     :: value

        integer(i4) :: i, code

        value = text

        do i = 1, len(text)
            code = iachar(text(i:i))
            if (code >= iachar('a') .and. code <= iachar('z')) value(i:i) = achar(code - 32)
        end do
    end function string_uppercase
end module combat_string
