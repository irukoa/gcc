! { dg-do run }
! { dg-additional-sources comdat_derived_type_2_aux.f90 }
!
! Two translation units compile the same module interface.  Their
! compiler-generated derived-type support symbols must be merged as
! one-only symbols at link time.

module comdat_derived_type_2
  implicit none

  type :: box
    integer :: tag = 42
    integer, allocatable :: values(:)
  end type box

end module comdat_derived_type_2

program main
  use comdat_derived_type_2
  implicit none

  type(box) :: b
  class(box), allocatable :: p

  if (b%tag /= 42) stop 1
  allocate (b%values, source=[1, 2, 3])
  if (any (b%values /= [1, 2, 3])) stop 2
  allocate (box :: p)
  select type (p)
  type is (box)
    p%tag = 7
  end select
  if (p%tag /= 7) stop 3
  call check_from_aux ()
end program main
! { dg-final { cleanup-modules "comdat_derived_type_2" } }
