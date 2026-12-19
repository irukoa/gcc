! { dg-do compile }
!
! Companion to comdat_derived_type_2.f90: compiles the same module
! interface in a second translation unit.

module comdat_derived_type_2
  implicit none

  type :: box
    integer :: tag = 42
    integer, allocatable :: values(:)
  end type box

end module comdat_derived_type_2

subroutine check_from_aux ()
  use comdat_derived_type_2
  implicit none

  type(box) :: b
  class(box), allocatable :: p

  if (b%tag /= 42) stop 4
  allocate (b%values, source=[1, 2, 3])
  if (any (b%values /= [1, 2, 3])) stop 5
  allocate (box :: p)
  select type (p)
  type is (box)
    p%tag = 7
  end select
  if (p%tag /= 7) stop 6
end subroutine check_from_aux
! { dg-final { cleanup-modules "comdat_derived_type_2" } }
