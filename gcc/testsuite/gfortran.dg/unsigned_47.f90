! { dg-do run }
! { dg-additional-options "-g -funsigned" }

! A type has to stay compatible with its TYPE_CANONICAL.  unsigned(kind=1)
! and unsigned(kind=4) pointed their TYPE_CANONICAL at character(kind=1)
! and character(kind=4), which differ from them in TYPE_STRING_FLAG, and
! the middle-end rejected the pair (verify_type) as soon as it emitted
! debug info for an array of the unsigned type that shares its bounds
! with a character array, so the front end crashed on -g.
program unsigned_canonical
  implicit none

  character(kind=1, len=2) :: c1
  character(kind=4, len=2) :: c4
  unsigned(kind=1) :: u1(2)
  unsigned(kind=4) :: u4(2)

  c1 = 'ab'
  c4 = 4_'ab'
  u1 = [97u_1, 98u_1]
  u4 = [97u_4, 98u_4]

  if (any (u1 /= [97u_1, 98u_1])) stop 1
  if (any (u4 /= [97u_4, 98u_4])) stop 2
  if (ichar (c1(1:1)) /= 97) stop 3
  if (ichar (c4(1:1)) /= 97) stop 4
end program unsigned_canonical
