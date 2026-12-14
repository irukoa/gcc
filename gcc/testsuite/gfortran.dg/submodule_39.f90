! { dg-do run }
! { dg-options "-Wexternal-argument-mismatch" }
!
! PR fortran/129534
!
! Test that a dummy procedure declared with a named interface, in the
! interface block of a module procedure, keeps that interface in the
! submodule that implements the procedure.  gfc_copy_dummy_sym copied the
! EXTERNAL attribute of the declaration but not IF_SOURCE, so the body of
! the submodule procedure could not pass a keyword actual argument, a
! dummy whose interface returns an array was rejected as an EXTERNAL
! function, and a positional call that omitted an optional dummy argument
! of the interface was compiled as if the interface were unknown: the
! argument arrived present, with a garbage value.  The dg-bogus lines
! guard the argument lists that -Wexternal-argument-mismatch builds from
! a call of a dummy whose interface is unknown.
!
module test_interfaces
  implicit none (type, external)

  abstract interface
     function objective_ifc (point, context) result (value)
       real, intent(in) :: point(:)
       real, intent(in), optional :: context
       real :: value
     end function objective_ifc
  end interface

  abstract interface
     function minimizer_ifc (point, objective) result (result)
       real, intent(in) :: point(:)
       procedure(objective_ifc) :: objective
       real :: result (size (point))
     end function minimizer_ifc
  end interface
end module test_interfaces

module test_m
  use test_interfaces
  implicit none (type, external)

  interface
     module function evaluate (point, objective) result (value)
       real, intent(in) :: point(:)
       procedure(objective_ifc) :: objective
       real :: value
     end function evaluate

     module function sweep (point, objective, minimizer) result (result)
       real, intent(in) :: point(:)
       procedure(objective_ifc) :: objective
       procedure(minimizer_ifc) :: minimizer
       real :: result (size (point))
     end function sweep
  end interface
end module test_m

submodule (test_m) test_sm
  implicit none (type, external)
contains
  module procedure evaluate
    ! An actual list may omit an optional dummy argument of the interface,
    ! and a keyword actual needs the interface of the declaration.
    value = objective (point)                        ! { dg-bogus "Different" }
    value = value + objective (point = point)        ! { dg-bogus "Different" }
    value = value + objective (point, context = 2.0) ! { dg-bogus "Different" }
  end procedure evaluate

  module procedure sweep
    ! An array-valued dummy procedure is not an EXTERNAL function.
    result = minimizer (point, objective)            ! { dg-bogus "Different" }
  end procedure sweep
end submodule test_sm

module test_objectives
  use test_interfaces
  implicit none (type, external)
contains
  function square (point, context) result (value)
    real, intent(in) :: point(:)
    real, intent(in), optional :: context
    real :: value

    value = sum (point ** 2)
    if (present (context)) value = value + context
  end function square

  function segment_minimum (point, objective) result (result)
    real, intent(in) :: point(:)
    procedure(objective_ifc) :: objective
    real :: result (size (point))

    result = objective (point)
  end function segment_minimum
end module test_objectives

program test
  use test_m
  use test_objectives
  implicit none (type, external)

  real :: segment (2)

  if (abs (evaluate ([3.0], square) - 29.0) > 1.0e-6) stop 1
  segment = sweep ([3.0, 4.0], square, segment_minimum)
  if (abs (segment (2) - 25.0) > 1.0e-6) stop 2
end program test
