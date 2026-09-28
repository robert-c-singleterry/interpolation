Submodule ( interpolation_data_mod ) interpolation_cubic_spline_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Algorithms from: ww2.odu.edu/~agodunov/computing/programs/book2/Ch01/spline.f90
!****************************************************************************************************
!
  Module Procedure CSpline
!
!======================================================================
! function ispline evaluates the cubic spline interpolation at point z
! ispline = y(i)+b(i)*(u-x(i))+c(i)*(u-x(i))**2+d(i)*(u-x(i))**3
! where  x(i) <= X0 <= x(i+1)
!----------------------------------------------------------------------
! input:
!   X0      = the abscissa at which the spline is to be evaluated
!   b, c, d = arrays of spline coefficients computed by spline
! output:
!   ispline = interpolated value at point u
!=======================================================================
!
    Integer(KIND=ikind) :: i, j, k
    Real(KIND=rkind)    :: dx
!
!  binary search for for i, such that x(i) <= u <= x(i+1)
!
    i = 1_ikind
    j = this%N1 + 1_ikind
!
    Do While ( j .gt. i+1_ikind )
       k = (i+j)/2_ikind
       If ( X0 .lt. this%X(k) ) Then
          j = k
       Else
          i = k
       End If
    End Do
!
!  evaluate spline interpolation
!
    dx = X0 - this%X(i)
    F0 = this%F1(i) + dx * ( this%B(i) + dx * ( this%C(i) + dx * this%D(i) ) )
!
  End Procedure CSpline
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure CSpline_Coeff
!
!======================================================================
!  Calculate the coefficients b(i), c(i), and d(i), i=1,2,...,n
!  for cubic spline interpolation
!  s(x) = y(i) + b(i)*(x-x(i)) + c(i)*(x-x(i))**2 + d(i)*(x-x(i))**3
!  for  x(i) <= x <= x(i+1)
!  Alex G: January 2010
!----------------------------------------------------------------------
!  input..
!  x = the arrays of data abscissas (in strictly increasing order)
!  y = the arrays of data ordinates
!  n = size of the arrays xi() and yi() (n>=2)
!  output..
!  b, c, d  = arrays of spline coefficients
!  comments ...
!  spline.f90 program is based on fortran version of program spline.f
!  the accompanying function ispline can be used for interpolation
!======================================================================
!
    Integer(KIND=ikind) :: i, j, gap
    Real(KIND=rkind)    :: h
!
    gap = n - 1_ikind
!
! check input
!
    If      ( n .lt. 2_ikind ) Then
       Write ( *, '(a)' ) 'Less than 2 points, cannot determine Cubic Spline coefficients'
       Success = .false.
    Else If ( n .lt. 3_ikind ) then
       b(1) = (y(2)-y(1))/(x(2)-x(1))   ! linear interpolation
       c(1) = 0.0_rkind
       d(1) = 0.0_rkind
       b(2) = b(1)
       c(2) = 0.0_rkind
       d(2) = 0.0_rkind
       Success = .true.
    Else
!
! step 1: preparation
!
       d(1) = x(2) - x(1)
       c(2) = (y(2) - y(1))/d(1)
       Do i = 2, gap
          d(i) = x(i+1) - x(i)
          b(i) = 2.0_rkind*(d(i-1) + d(i))
          c(i+1) = (y(i+1) - y(i))/d(i)
          c(i) = c(i+1) - c(i)
       End Do
!
! step 2: end conditions
!
       b(1) = -d(1)
       b(n) = -d(n-1)
       c(1) = 0.0_rkind
       c(n) = 0.0_rkind
       If ( n .ne. 3 ) Then
          c(1) = c(3)/(x(4)-x(2)) - c(2)/(x(3)-x(1))
          c(n) = c(n-1)/(x(n)-x(n-2)) - c(n-2)/(x(n-1)-x(n-3))
          c(1) = c(1)*d(1)**2/(x(4)-x(1))
          c(n) = -c(n)*d(n-1)**2/(x(n)-x(n-3))
       End If
!
! step 3: forward elimination
!
       Do i = 2, n
          h = d(i-1)/b(i-1)
          b(i) = b(i) - h*d(i-1)
          c(i) = c(i) - h*c(i-1)
       End Do
!
! step 4: back substitution
!
       c(n) = c(n)/b(n)
       Do j = 1, gap
          i = n - j
          c(i) = (c(i) - d(i)*c(i+1))/b(i)
       End Do
!
! step 5: compute spline coefficients
!
       b(n) = (y(n) - y(gap))/d(gap) + d(gap)*(c(gap) + 2.0_rkind*c(n))
       do i = 1, gap
          b(i) = (y(i+1) - y(i))/d(i) - d(i)*(c(i+1) + 2.0_rkind*c(i))
          d(i) = (c(i+1) - c(i))/d(i)
          c(i) = 3.0_rkind*c(i)
       End Do
       c(n) = 3.0_rkind*c(n)
       d(n) = d(n-1)
!
       Success = .true.
!
    End If
!
  End Procedure CSpline_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_cubic_spline_smod
