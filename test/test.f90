Program test
!
  Use kind_parameters_mod
  Use interpolation_data_mod
!
  Integer(KIND=ikind)                             :: NX=10, NY=9, NZ=8, i, j, k, i1, i2, j1, j2, k1, k2
!
  Real(KIND=rkind)                                :: X0, Y0, Z0
  Real(KIND=rkind), Allocatable, Dimension(:)     :: X, Y, Z
  Real(KIND=rkind), Allocatable, Dimension(:)     :: F1, F1C
  Real(KIND=rkind), Allocatable, Dimension(:,:)   :: F2
  Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3
!
  Type ( Interpolation_Data )                     :: ID
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing X independant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( X(NX) )
  Do i = 1, NX
     X(i) = i*i
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing Y independant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( Y(NY) )
  Do j = 1, NY
     Y(j) = j*j
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing Z independant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( Z(NZ) )
  Do k = 1, NZ
     Z(k) = k*k
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing 1D dependant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( F1(NX) )
  Do i = 1, NX
     F1(i) = X(i)*X(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing 1D dependant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( F1C(NX) )
  Do i = 1, NX
     F1C(i) = X(i)*X(i)*X(i)
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing 2D dependant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( F2(NX,NY) )
  Do j = 1, NY
     Do i = 1, NX
        F2(i,j) = X(i)*X(i) + Y(j)*Y(j)
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing 3D dependant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( F3(NX,NY,NZ) )
  Do k = 1, NZ
     Do j = 1, NY
        Do i = 1, NX
           F3(i,j,k) = X(i)*X(i) + Y(j)*Y(j) + Z(k)*Z(k)
        End Do
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Cubic Spline algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_Algorithm ( ID%Cubic_Spline )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Cubic Spline 1D interpolation and extrapolation  with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_function ( X, F1C )
!
  X0 = 1.5_rkind
  If ( absolute ( ID%Spline_Interpolate ( X0 ), X0*X0*X0 ) ) Error Stop "Cubic Spline Interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 15.0_rkind
  If ( absolute ( ID%Spline_Interpolate ( X0 ), X0*X0*X0 ) ) Error Stop "Cubic Spline Extrapolation on 1D interpolation Failed with increasing indep data"
!
  Call ID%clear()
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Lagrange algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_Algorithm ( ID%Lagrange )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear and Quadratic 1D interpolation and extrapolation  with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_function ( X, F1 )
!
  Call ID%set_order ( 1 )
!
  X0 = 1.5_rkind
  i1 = int(X0)
  i2 = i1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0), linear(X0,X(i1),X(i2),F1(i1),F1(i2)) ) ) Error Stop "Linear Interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 15.0_rkind
  i1 = NX - 1
  i2 = i1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0), linear(X0,X(i1),X(i2),F1(i1),F1(i2)) ) ) Error Stop "Linear Extrapolation on 1D interpolation Failed with increasing indep data"
!
  Call ID%set_order ( 2 )
!
  X0 = 1.5_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0 ), X0*X0 ) ) Error Stop "Quadratic Interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 15.0_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0 ), X0*X0 ) ) Error Stop "Quadratic Extrapolation on 1D interpolation Failed with increasing indep data"
!
  Call ID%clear()
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear and Quadratic 2D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_function ( X, Y, F2 )
!
  Call ID%set_order ( 1, 1 )
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  i1 = int(X0)
  i2 = i1 + 1
  j1 = int(Y0)
  j2 = j1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0,Y0), bilinear(X0,Y0,X(i1),X(i2),Y(j1),Y(j2),F2(i1,j1),F2(i1,j2),F2(i2,j1),F2(i2,j2)) ) ) Error Stop "Linear Interpolation on 2D interpolation Failed with increasing indep data"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  i1 = NX - 1
  i2 = i1 + 1
  j1 = NY - 1
  j2 = j1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0,Y0), bilinear(X0,Y0,X(i1),X(i2),Y(j1),Y(j2),F2(i1,j1),F2(i1,j2),F2(i2,j1),F2(i2,j2)) ) ) Error Stop "Linear Extrapolation on 2D interpolation Failed with increasing indep data"
!
  Call ID%set_order ( 2, 2 )
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0, Y0 ), X0*X0+Y0*Y0 ) ) Error Stop "Quadratic Interpolation on 2D interpolation Failed with increasing indep data"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0, Y0 ), X0*X0+Y0*Y0 ) ) Error Stop "Quadratic Extrapolation on 2D interpolation Failed with increasing indep data"
!
  Call ID%clear()
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear and Quadratic 3D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Call ID%set_function ( X, Y, Z, F3 )
!
  Call ID%set_order ( 1, 1, 1 )
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  Z0 = 4.5_rkind
  i1 = int(X0)
  i2 = i1 + 1
  j1 = int(Y0)
  j2 = j1 + 1
  k1 = int(Z0)
  k2 = k1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0,Y0,Z0), trilinear(X0,Y0,Z0,X(i1),X(i2),Y(j1),Y(j2),Z(k1),Z(k2), &
                                                      F3(i1,j1,k1),F3(i2,j1,k1),F3(i1,j1,k2),F3(i2,j1,k2), &
                                                      F3(i1,j2,k1),F3(i2,j2,k1),F3(i1,j2,k2),F3(i2,j2,k2) ) ) ) Error Stop "Linear Interpolation on 3D interpolation Failed with increasing indep data"
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  Z0 = 25.0_rkind
  i1 = NX - 1
  i2 = i1 + 1
  j1 = NY - 1
  j2 = j1 + 1
  k1 = NZ - 1
  k2 = k1 + 1
  If ( absolute ( ID%Lagrange_Interpolate(X0,Y0,Z0), trilinear(X0,Y0,Z0,X(i1),X(i2),Y(j1),Y(j2),Z(k1),Z(k2), &
                                                      F3(i1,j1,k1),F3(i2,j1,k1),F3(i1,j1,k2),F3(i2,j1,k2), &
                                                      F3(i1,j2,k1),F3(i2,j2,k1),F3(i1,j2,k2),F3(i2,j2,k2) ) ) ) Error Stop "Linear Extrapolation on 3D interpolation Failed with increasing indep data"
!
  Call ID%set_order ( 2, 2, 2 )
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  Z0 = 4.5_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0, Y0, Z0 ), X0*X0+Y0*Y0+Z0*Z0 ) ) Error Stop "Quadratic Interpolation on 3D interpolation Failed with increasing indep data"
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  Z0 = 25.0_rkind
  If ( absolute ( ID%Lagrange_Interpolate ( X0, Y0, Z0 ), X0*X0+Y0*Y0+Z0*Z0 ) ) Error Stop "Quadratic Extrapolation on 3D interpolation Failed with increasing indep data"
!
  Call ID%clear()
!
  Print *, "Test passed."
!
Contains
!
  elemental function absolute ( val, expect ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect
    logical                      :: failed
    real(KIND=rkind)             :: re, tol
!
    tol = 1.0e-7_rkind
!
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/expect
    else
       re = abs(val-expect)
    end if
!
    if ( re .le. tol ) then
       failed = .false.
    else
       failed = .true.
    end If
!
 end function absolute
!
 elemental function linear ( x, x1, x2, f1, f2 ) result ( ans )
   real(kind=rkind), intent(in) :: x, x1, x2, f1, f2
   real(kind=rkind)             :: ans
   ans = f1 + (x-x1) * (f2-f1) / (x2-x1)
 end function linear
!
 elemental function bilinear ( x, y, x1, x2, y1, y2, f11, f12, f21, f22 ) result ( ans )
   real(kind=rkind), intent(in) :: x, y, x1, x2, y1, y2, f11, f12, f21, f22
   real(kind=rkind)             :: ans
   ans = ( f11*(x2-x)*(y2-y) + f21*(x-x1)*(y2-y) + f12*(x2-x)*(y-y1) + f22*(x-x1)*(y-y1) )  / (x2-x1) / (y2-y1)
 end function bilinear
!
 elemental function trilinear ( x, y, z, x0, x1, y0, y1, z0, z1, c000, c100, c001, c101, c010, c110, c011, c111 ) result ( ans )
   real(kind=rkind), intent(in) :: x, y, z, x0, x1, y0, y1, z0, z1, c000, c100, c001, c101, c010, c110, c011, c111
   real(kind=rkind)             :: ans
   real(kind=rkind)             :: xd, yd, zd, c00, c01, c10, c11, c0, c1
   xd = (x-x0)/(x1-x0)
   yd = (y-y0)/(y1-y0)
   zd = (z-z0)/(z1-z0)
   c00 = c000*(1.0_rkind-xd) + c100*xd
   c01 = c001*(1.0_rkind-xd) + c101*xd
   c10 = c010*(1.0_rkind-xd) + c110*xd
   c11 = c011*(1.0_rkind-xd) + c111*xd
   c0 = c00*(1.0_rkind-yd) + c10*yd
   c1 = c01*(1.0_rkind-yd) + c11*yd
   ans = c0*(1.0_rkind-zd) + c1*zd
 end function trilinear
!
End Program test
