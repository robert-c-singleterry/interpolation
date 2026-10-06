Submodule ( interpolation_data_mod ) interpolation_cubic_spline_smod
!
  Implicit None
!
Contains
!
  Module Procedure Cubic_Spline_1D
     F0 = splint ( this%X, this%F1, this%N1, this%B_1D, this%C_1D, this%D_1D, X0 )
  End Procedure Cubic_Spline_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Cubic_Spline_2D
!
     Integer(KIND=ikind)                         :: i, j
     Real(KIND=rkind), Allocatable, Dimension(:) :: f_x, b, c, d, f
!
     Allocate ( f_x(this%N2(2)) )
     Do j = 1, this%N2(2)
        Allocate ( b(this%N2(1)) )
        Allocate ( c(this%N2(1)) )
        Allocate ( d(this%N2(1)) )
        Allocate ( f(this%N2(1)) )
        Do i = 1, this%N2(1)
           b(i) = this%B_2D(i,j)
           c(i) = this%C_2D(i,j)
           d(i) = this%D_2D(i,j)
           f(i) = this%F2  (i,j)
        End Do
        f_x(j) = splint ( this%X, f, this%N2(1), b, c, d, Y0 )
        Deallocate ( b, c, d, f )
     End Do
!
     Call spline ( this%Y, f_x, this%N2(2), b, c, d     )
     F0 = splint ( this%Y, f_x, this%N2(2), b, c, d, X0 )
     Deallocate ( b, c, d, f_x )
!
  End    Procedure Cubic_Spline_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Cubic_Spline_3D
!
     Integer(KIND=ikind)                           :: j, k
     Real(KIND=rkind), Allocatable, Dimension(:  ) :: f_z
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: f_yz
     Real(KIND=rkind), Allocatable, Dimension(:)   :: b, c, d, f
!
     Allocate ( f_yz(this%N3(2),this%N3(3)) )
     Do k = 1, this%N3(3)
        Do j = 1, this%N3(2)
           Allocate ( b(this%N3(1)) )
           Allocate ( c(this%N3(1)) )
           Allocate ( d(this%N3(1)) )
           Allocate ( f(this%N3(1)) )
           b(:) = this%B_3D(:,j,k)
           c(:) = this%C_3D(:,j,k)
           d(:) = this%D_3D(:,j,k)
           f(:) = this%F3  (:,j,k)
           f_yz(j,k) = splint ( this%X, f, this%N3(1), b, c, d, X0 )
           Deallocate ( b, c, d, f )
        End Do
     End Do
!
     Allocate ( f_z(this%N3(3)) )
     Do k = 1, this%N3(3)
        Call spline     ( this%Y, f_yz(:,k), this%N3(2), b, c, d )
        f_z(k) = splint ( this%Y, f_yz(:,k), this%N3(2), b, c, d, Y0 )
     End Do
!
!
     Call spline ( this%Z, f_z, this%N3(3), b, c, d )
     F0 = splint ( this%Z, f_z, this%N3(3), b, c, d, Z0 )
     Deallocate ( b, c, d, f_z, f_yz )
!
  End    Procedure Cubic_Spline_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Cubic_Spline_1D_Coeff
     Call spline ( this%X, this%F1, this%N1, this%B_1D, this%C_1D, this%D_1D )
     Success = .true.
  End Procedure Cubic_Spline_1D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Cubic_Spline_2D_Coeff
!
     Integer(KIND=ikind)                         :: j
     Real(KIND=rkind), Allocatable, Dimension(:) :: b, c, d, f
!
     Allocate ( this%B_2D(this%N2(1),this%N2(2)) )
     Allocate ( this%C_2D(this%N2(1),this%N2(2)) )
     Allocate ( this%D_2D(this%N2(1),this%N2(2)) )
!
     Do j = 1, this%N2(2)
        Allocate ( F(this%N2(1)) )
        f(:) = this%F2(:,j)
        Call spline ( this%X, F, this%N2(1), b, c, d )
        this%B_2D(:,j) = b
        this%C_2D(:,j) = c
        this%D_2D(:,j) = d
        Deallocate ( b, c, d, f )
     End Do
!
     Success = .true.
!
   End    Procedure Cubic_Spline_2D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Cubic_Spline_3D_Coeff
!
     Integer(KIND=ikind)                         :: i, j, k
     Real(KIND=rkind), Allocatable, Dimension(:) :: b, c, d, f
!
     Allocate ( this%B_3D(this%N3(1),this%N3(2),this%N3(3)) )
     Allocate ( this%C_3D(this%N3(1),this%N3(2),this%N3(3)) )
     Allocate ( this%D_3D(this%N3(1),this%N3(2),this%N3(3)) )
!
     Do k = 1, this%N3(3)
        Do j = 1, this%N3(2)
           Allocate ( f(this%N3(1)) )
           f(:) = this%F3(:,j,k)
           Call spline ( this%X, f, this%N3(1), b, c, d )
           this%B_3D(:,j,k) = b
           this%C_3D(:,j,k) = c
           this%D_3D(:,j,k) = d
           Deallocate ( b, c, d,f )
        End Do
     End Do
!
     Success = .true.
!
   End    Procedure Cubic_Spline_3D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Pure Function splint ( x_in, y_in, n, b_in, c_in, d_in, x0 ) Result ( f0 )
!
    Implicit None
!
    Integer(KIND=ikind),               Intent(in) :: n
    Real(KIND=rkind),    Dimension(:), Intent(in) :: x_in, y_in, b_in, c_in, d_in
    Real(KIND=rkind),                  Intent(in) :: x0
    Real(KIND=rkind)                              :: f0
!
    Integer(KIND=ikind)                           :: i, j, k
    Real(KIND=rkind)                              :: dx
    Real(KIND=rkind), Allocatable, Dimension(:)   :: x, y, b, c, d
!
    Allocate ( x(n), source=x_in )
    Allocate ( y(n), source=y_in )
    Allocate ( b(n), source=b_in )
    Allocate ( c(n), source=c_in )
    Allocate ( d(n), source=d_in )
!
    i = 1_ikind
    j = n + 1_ikind
    Do While ( j .gt. i+1_ikind )
       k = (i+j) / 2_ikind
       If ( x0 .lt. x(k) ) Then
          j = k
       Else
          i = k
       End If
    End Do
!
    dx = x0 - x(i)
    f0 = y(i) + dx * ( b(i) + dx * ( c(i) + dx * d(i) ) )
!
    Deallocate ( x, y, b, c, d )
!
  End Function splint
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Subroutine spline ( x_in, y_in, n, b, c, d )
!
    Implicit None
!
    Integer(KIND=ikind),                         Intent(in)  :: n
    Real(KIND=rkind),              Dimension(:), Intent(in)  :: x_in, y_in
    Real(KIND=rkind), Allocatable, Dimension(:), Intent(out) :: b, c, d

    Integer(KIND=ikind)                                      :: i, j, gap
    Real(KIND=rkind)                                         :: h
    Real(KIND=rkind), Allocatable, Dimension(:)              :: x, y
!
    gap = n - 1_ikind
!
    Allocate ( x(n), source=x_in )
    Allocate ( y(n), source=y_in )
!
    Allocate ( b(n), source=0.0_rkind )
    Allocate ( c(n), source=0.0_rkind )
    Allocate ( d(n), source=0.0_rkind )
!
! check input
!
    If      ( n .lt. 2_ikind ) Then
       Write ( *, '(a)' ) 'Less than 2 points, cannot determine Cubic Spline coefficients'
    Else If ( n .lt. 3_ikind ) then
       b(1) = (y(2)-y(1))/(x(2)-x(1))   ! linear interpolation
       c(1) = 0.0_rkind
       d(1) = 0.0_rkind
       b(2) = b(1)
       c(2) = 0.0_rkind
       d(2) = 0.0_rkind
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
    End If
!
    Deallocate ( x, y )
!
  End Subroutine spline
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_cubic_spline_smod
