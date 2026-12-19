! { dg-do compile { target elf } }
!
! Check that compiler-generated derived-type support symbols are emitted
! as one-only symbols.

module comdat_derived_type_1
  implicit none

  type :: box
    integer :: tag = 42
    integer, allocatable :: values(:)
  contains
    final :: destroy_box
  end type box

contains

  subroutine destroy_box(self)
    type(box), intent(inout) :: self
  end subroutine destroy_box

  integer function inspect(x)
    class(*), intent(in) :: x
    select type (x)
    type is (box)
      inspect = x%tag
    class default
      inspect = 0
    end select
  end function inspect

end module comdat_derived_type_1
! { dg-final { scan-assembler "__comdat_derived_type_1_MOD___def_init_comdat_derived_type_1_Box.*comdat" } }
! { dg-final { scan-assembler "__comdat_derived_type_1_MOD___vtab_comdat_derived_type_1_Box.*comdat" } }
! { dg-final { scan-assembler "__comdat_derived_type_1_MOD___copy_comdat_derived_type_1_Box.*comdat" } }
! { dg-final { scan-assembler "__comdat_derived_type_1_MOD___final_comdat_derived_type_1_Box.*comdat" } }
