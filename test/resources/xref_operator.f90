module vec_mod
!@def vec_mod#1
!@ref vec_mod#1,94
 implicit none
 type :: vec_t
      real :: v(3)
 contains
      procedure :: add_vec
      procedure :: sub_vec
      procedure :: assign_vec
!@def assign_vec#48
!@ref assign_vec#10,23,48,53
      procedure :: assign_real
!@def assign_real#55
!@ref assign_real#13,23,55,59
      procedure :: eq_vec
      generic :: operator(+) => add_vec
!@def +#17
      generic :: operator(.sub.) => sub_vec
!@def .sub.#19
      generic :: operator(==) => eq_vec
!@def ==#21
      generic, public :: assignment(=) => assign_vec, assign_real
!@def =#23
 end type vec_t

 interface operator(.dot.)
!@def .dot.#27
      module procedure dot_vec
 end interface operator(.dot.)
!@ref .dot.#27,30,86

contains

 function add_vec(a, b) result(c)
      type(vec_t), intent(in) :: a, b
      type(vec_t) :: c
      c%v = a%v + b%v
!@ref +#17,38,78,92
 end function add_vec

 function sub_vec(a, b) result(c)
      type(vec_t), intent(in) :: a, b
      type(vec_t) :: c
      c%v = a%v - b%v
 end function sub_vec

 subroutine assign_vec(lhs, rhs)
      type(vec_t), intent(out) :: lhs
      type(vec_t), intent(in) :: rhs
      lhs%v = rhs%v
!@ref =#23,51,58,64,70,38,45,78,81,84,86,88,91,92
 end subroutine assign_vec

 subroutine assign_real(lhs, rhs)
      type(vec_t), intent(out) :: lhs
      real, intent(in) :: rhs
      lhs%v = rhs
 end subroutine assign_real

 function eq_vec(a, b) result(eq)
      type(vec_t), intent(in) :: a, b
      logical :: eq
      eq = all(a%v == b%v)
 end function eq_vec

 function dot_vec(a, b) result(d)
      type(vec_t), intent(in) :: a, b
      real :: d
      d = sum(a%v * b%v)
 end function dot_vec

 subroutine use_ops(a, b, c, r)
      type(vec_t), intent(in) :: a, b
      type(vec_t), intent(out) :: c
      real, intent(out) :: r
      logical :: same
      c = a + b
!@def +#17
!@ref +#17,38,78,92
      c = a .sub. b
!@def .sub.#19
!@ref .sub.#19,81,84
      c = a .SUB. b
!@def .sub.#19
      r = a .dot. b
!@def .dot.#27
      same = a == b
!@def ==#21
!@ref ==#21,64,88,91
      if (a == b) c = a
      c = c + a
 end subroutine use_ops
end module vec_mod
