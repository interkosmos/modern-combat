! Author:  Philipp Engel
! Licence: ISC
module combat_kind
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
    implicit none (type, external)
    private

    integer, parameter, public :: i4 = int32
    integer, parameter, public :: i8 = int64
    integer, parameter, public :: r4 = real32
    integer, parameter, public :: r8 = real64
    integer, parameter, public :: wp = r8
end module combat_kind
