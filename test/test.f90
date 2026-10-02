Program test
!
  Use kind_parameters_mod
  Use interpolation_data_mod
!
  Integer(KIND=ikind)                             :: NX=10, NY=9, NZ=8, i, j, k
!
  Real(KIND=rkind)                                :: X0, Y0, Z0, F0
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
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Cubic Spline algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Cubic Spline 1D interpolation and extrapolation  with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Cubic_Spline()  ) Error Stop "Cubic Spline Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1C )       ) Error Stop "Cubic Spline set function failed"
!
  X0 = 1.5_rkind
  F0 = X0 * X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Cubic Spline interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 150.0_rkind
  F0 = X0 * X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Cubic Spline extrapolation on 1D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                       ) Error Stop "Cubic Spline reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Lagrange algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 1D interpolation and extrapolation  with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange()      ) Error Stop "Lagrange 1D set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 )        ) Error Stop "Lagrange 1D set function failed"
!
  If ( .not. ID%set_order ( 1 )               ) Error Stop "Lagrange 1D set order to 1 failed"
!
  X0 = 1.5_rkind
  F0 = 3.5_rkind
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Lagrange 1D interpolation with order 1 failed"
!
  X0 = 15.0_rkind
  F0 = 231.0_rkind
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Lagrange 1D extrapolation with order 1 failed"
!
  If ( .not. ID%set_order ( 2 )               ) Error Stop "Lagrange 1D set order to 2 failed"
!
  X0 = 1.5_rkind
  F0 = X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Lagrange 1D interpolation with order 2 failed"
!
  X0 = 15.0_rkind
  F0 = X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Lagrange 1D extrapolation with order 2 failed"
!
  If ( .not. ID%reset()                       ) Error Stop "Lagrange 1D reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 2D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange()          ) Error Stop "Lagrange 2D set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 )         ) Error Stop "Lagrange 2D set function failed"
!
  If ( .not. ID%set_order ( 1, 1 )                ) Error Stop "Lagrange 2D set order to 1,1 failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  F0 = 17.0_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "Lagrange 2D interpolation with order 1,1 failed"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  F0 = 651.0_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "Lagrange 2D extrapolation with order 1,1 failed"
!
  If ( .not. ID%set_order ( 2, 2 )                ) Error Stop "Lagrange 2D set order 2,2 failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  F0 = X0*X0 + Y0*Y0
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "Lagrange 2D interpolation with order 2,2 failed"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  F0 = X0*X0 + Y0*Y0
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "Lagrange 2D extrapolation with order 2,2 failed"
!
  If ( .not. ID%reset()                           ) Error Stop "Lagrange 2D reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 3D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange()              ) Error Stop "Lagrange 3D set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 )          ) Error Stop "Lagrange 3D set function failed"
!
  If ( .not. ID%set_order ( 1, 1, 1 )                 ) Error Stop "Lagrange 3D set order 1,1,1 failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  Z0 = 4.5_rkind
  F0 = 39.5_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "Lagrange 3D interpolation with order 1,1,1 failed"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  Z0 = 25.0_rkind
  F0 = 1276.0_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "Lagrange 3D extrapolation with order 1,1,1 failed"
!
  If ( .not. ID%set_order ( 2, 2, 2 )                 ) Error Stop "Lagrange 3D set order failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  Z0 = 4.5_rkind
  F0 = X0*X0 + Y0*Y0 + Z0*Z0
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "Lagrange 3D interpolation with order 2,2,2 failed"
!
  X0 = 15.0_rkind
  Y0 = 20.0_rkind
  Z0 = 25.0_rkind
  F0 = X0*X0 + Y0*Y0 + Z0*Z0
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "Lagrange 3D extrapolation with order 2,2,2 failed"
!
  If ( .not. ID%reset()                               ) Error Stop "Lagrange 3D reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Linear algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 1D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear()        ) Error Stop "Linear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 )        ) Error Stop "Linear set function failed"
!
  X0 = 1.5_rkind
  F0 = 3.5_rkind
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "Linear interpolation on 1D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                       ) Error Stop "Linear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 2D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear()            ) Error Stop "BiLinear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 )         ) Error Stop "BiLinear set function failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  F0 = 17.0_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "Linear interpolation on 2D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                           ) Error Stop "Linear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 3D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear()                ) Error Stop "TriLinear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 )          ) Error Stop "TriLinear set function failed"
!
  X0 = 1.5_rkind
  Y0 = 3.5_rkind
  Z0 = 4.5_rkind
  F0 = 108.8333333333334_rkind
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "TriLinear interpolation on 3D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                               ) Error Stop "TriLinear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Iterative Polynomial algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 1D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial()    ) Error Stop "1D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 )       ) Error Stop "1D Polynomial set function failed"
!
  X0 = 1.5_rkind
  F0 = X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "1D Polynomial interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 150.0_rkind
  F0 = X0 * X0
  If ( absolute ( ID%Interpolate ( X0 ), F0 ) ) Error Stop "1D Polynomial extrapolation on 1D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                       ) Error Stop "1D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 2D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial()        ) Error Stop "2D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 )         ) Error Stop "2D Polynomial set function failed"
!
  X0 = 1.5_rkind
  F0 = X0*X0 + Y0*Y0
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "2D Polynomial interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 150.0_rkind
  F0 = X0*X0 + Y0*Y0
  If ( absolute ( ID%Interpolate ( X0, Y0 ), F0 ) ) Error Stop "2D Polynomial extrapolation on 1D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                           ) Error Stop "2D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 3D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial()            ) Error Stop "3D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 )          ) Error Stop "3D Polynomial set function failed"
!
  X0 = 1.5_rkind
  F0 = X0*X0 + Y0*Y0 + Z0*Z0
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "3D Polynomial interpolation on 1D interpolation Failed with increasing indep data"
!
  X0 = 150.0_rkind
  F0 = X0*X0 + Y0*Y0 + Z0*Z0
  If ( absolute ( ID%Interpolate ( X0, Y0, Z0 ), F0 ) ) Error Stop "3D Polynomial extrapolation on 1D interpolation Failed with increasing indep data"
!
  If ( .not. ID%reset()                               ) Error Stop "3D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! All passed
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Print *, "Test passed."
!
Contains
!
  pure function absolute ( val, expect ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect
    logical                      :: failed
    real(KIND=rkind)             :: re, tol
!
    tol = 1.0e-14_rkind
!
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/abs(expect)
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
End Program test
