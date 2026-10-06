Program test
!
  Use kind_parameters_mod
  Use interpolation_data_mod
!
  Implicit None
!
  Integer(KIND=ikind), Parameter                  :: NX = 10, NY = 9, NZ = 8
!
  Real(KIND=rkind),    Parameter                  :: X0I = 1.5_rkind, X0E = 150.0_rkind
  Real(KIND=rkind),    Parameter                  :: Y0I = 3.5_rkind, Y0E = 200.0_rkind
  Real(KIND=rkind),    Parameter                  :: Z0I = 4.5_rkind, Z0E = 250.0_rkind
!
  Real(KIND=rkind),    Parameter                  :: gen_tol = 1.0e-14_rkind
!
  Integer(KIND=ikind)                             :: i, j, k
!
  Real(KIND=rkind)                                :: X0, Y0, Z0, F0, EX, RE, tol
  Real(KIND=rkind), Allocatable, Dimension(:)     :: X, Y, Z, G, E
  Real(KIND=rkind), Allocatable, Dimension(:)     :: F1
  Real(KIND=rkind), Allocatable, Dimension(:,:)   :: F2
  Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3
!
  Real(KIND=rkind)                                :: Func1,    Func2,    Func3
  Real(KIND=rkind)                                :: REFunc
!
  Character(LEN=2)                                :: D
  Character(LEN=16)                               :: Algo
!
  Logical                                         :: debug = .false.
!
  Type ( Interpolation_Data )                     :: ID
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Statement Functions
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  REFunc  (x0,y0) = abs(x0-y0)/abs(y0)
!
  Func1   (x0      ) = x0*x0
  Func2   (x0,y0   ) = x0*x0 + y0*y0
  Func3   (x0,y0,z0) = x0*x0 + y0*y0 + z0*z0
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
     F1(i) = Func1(X(i))
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set up increasing 2D dependant variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Allocate ( F2(NX,NY) )
  Do j = 1, NY
     Do i = 1, NX
        F2(i,j) = Func2(X(i),Y(j))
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
           F3(i,j,k) = Func3(X(i),Y(j),Z(k))
        End Do
     End Do
  End Do
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 1D Algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  D = '1D'
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 1D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange() ) Error Stop "1D Lagrange set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 ) ) Error Stop "1D Lagrange set function failed"
!
  If ( .not. ID%set_order ( 1 ) ) Error Stop "1D Lagrange set order to 1 failed"
!
  Algo = 'Lagrange order 1'
!
  Do i = 1, NX
     X0 = X(i) 
     EX = Func1(X0)
     F0 = ID%Interpolate(X0)
     RE = REFunc(F0,EX)
     tol = gen_tol
     If ( debug ) Then
        Write ( *, 1 ) '1D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     End If
     If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 1 interp failed on nodes"
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = 0.6_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 1 interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = 0.2_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Lagrange order 1 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 1 extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%set_order ( 2 ) ) Error Stop "1D Lagrange set order to 2 failed"
!
  Algo = 'Lagrange order 2'
!
  Do i = 1, NX
     X0 = X(i) 
     EX = Func1(X0)
     F0 = ID%Interpolate(X0)
     RE = REFunc(F0,EX)
     tol = gen_tol
     If ( debug ) Then
        Write ( *, 1 ) '1D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     End If
     If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 2 interp failed over nodes"
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 2 interp failed not on a node"
  Write ( *, 2 ) D, algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Lagrange order 2 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Lagrange order 2 extrap with order 2 failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "1D Lagrange reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 1D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear() ) Error Stop "1D Linear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 ) ) Error Stop "1D Linear set function failed"
!
  Algo = 'Linear'
!
  Do i = 1, NX
     X0 = X(i) 
     EX = Func1(X0)
     F0 = ID%Interpolate(X0)
     RE = REFunc(F0,EX)
     tol = gen_tol
     If ( debug ) Then
        Write ( *, 1 ) '1D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     End If
     If ( absolute ( F0, EX, tol ) ) Error Stop "1D Linear interp failed over nodes"
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = 0.6_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Linear interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = 0.2_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Linear extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Linear extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "1D Linear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 1D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial() ) Error Stop "1D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 ) ) Error Stop "1D Polynomial set function failed"
!
  Algo = 'Polynomial'
!
  Do i = 1, NX
     X0 = X(i)
     EX = Func1(X0)
     F0 = ID%Interpolate(X0)
     RE = REFunc(F0,EX)
     tol = gen_tol
     If ( debug ) Then
        Write ( *, 1 ) '1D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     End If
     If ( absolute ( F0, EX, tol ) ) Error Stop "1D Polynomial interp failed over nodes"
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Polynomial interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Polynomial extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Polynomial extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "1D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Cubic Spline 1D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Cubic_Spline() ) Error Stop "1D Cubic Spline Set algorithm failed"
!
  If ( .not. ID%set_function ( X, F1 ) ) Error Stop "1D Cubic Spline set function failed"
!
  Algo = 'Cubic Spline'
!
  Do i = 1, NX
     X0 = X(i) 
     EX = Func1(X0)
     F0 = ID%Interpolate(X0)
     RE = REFunc(F0,EX)
     tol = gen_tol
     If ( debug ) Then
        Write ( *, 1 ) '1D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     End If
     If ( absolute ( F0, EX, tol ) ) Error Stop "1D Cubic Spline interp failed over nodes"
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Cubic Spline interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  EX = Func1(X0)
  F0 = ID%Interpolate(X0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '1D Cubic Spline extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, 0.0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "1D Cubic Spline extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "1D Cubic Spline reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 2D Algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  D = '2D'
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 2D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange() ) Error Stop "2D Lagrange set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 ) ) Error Stop "2D Lagrange set function failed"
!
  If ( .not. ID%set_order ( 1, 1 ) ) Error Stop "2D Lagrange set order to 1 failed"
!
  Algo = 'Lagrange order 1'
!
  Do i = 1, NX
     Do j = 1, NY
        X0 = X(i)
        Y0 = Y(j)
        EX = Func2(X0,Y0)
        F0 = ID%Interpolate(X0,Y0)
        RE = REFunc(F0,EX)
        tol = gen_tol
        If ( debug ) Then
           Write ( *, 1 ) '2D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
        End If
        If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 1 interp failed over nodes"
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = 0.6_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 1 interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = 0.4_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Lagrange order 1 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 1 extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%set_order ( 2, 2 ) ) Error Stop "2D Lagrange set order to 2 failed"
!
  Algo = 'Lagrange order 2'
!
  Do i = 1, NX
     Do j = 1, NY
        X0 = X(i) 
        Y0 = Y(j)
        EX = Func2(X0,Y0)
        F0 = ID%Interpolate(X0,Y0)
        RE = REFunc(F0,EX)
        tol = gen_tol
        If ( debug ) Then
           Write ( *, 1 ) '2D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
        End If
        If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 2 interp failed over nodes"
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 2 interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Lagrange order 2 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Lagrange order 2 extrap with order 2 failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "2D Lagrange reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 2D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear() ) Error Stop "2D Linear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 ) ) Error Stop "2D Linear set function failed"
!
  Algo = 'Linear'
!
  Do i = 1, NX
     Do j = 1, NY
        X0 = X(i) 
        Y0 = Y(j)
        EX = Func2(X0,Y0)
        F0 = ID%Interpolate(X0,Y0)
        RE = REFunc(F0,EX)
        tol = gen_tol
        If ( debug ) Then
           Write ( *, 1 ) '2D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
        End If
        If ( absolute ( F0, EX, tol ) ) Error Stop "2D Linear interp failed over nodes"
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = 0.6_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Linear interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = 0.4_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Linear extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Linear extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "2D Linear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 2D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial() ) Error Stop "2D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 ) ) Error Stop "2D Polynomial set function failed"
!
  Algo = 'Polynomial'
!
  Do i = 1, NX
     Do j = 1, NY
        X0 = X(i)
        Y0 = Y(j)
        EX = Func2(X0,Y0)
        F0 = ID%Interpolate(X0,Y0)
        RE = REFunc(F0,EX)
        tol = gen_tol
        If ( debug ) Then
           Write ( *, 1 ) '2D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
        End If
        If ( absolute ( F0, EX, tol ) ) Error Stop "2D Polynomial interp failed over nodes"
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Polynomial interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Polynomial extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Polynomial extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "2D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Cubic Spline 2D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Cubic_Spline() ) Error Stop "2D Cubic Spline Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, F2 ) ) Error Stop "2D Cubic Spline set function failed"
!
  Algo = 'Cubic Spline'
!
  Do i = 1, NX
     Do j = 1, NY
        X0 = X(i) 
        Y0 = Y(j)
        EX = Func2(X0,Y0)
        F0 = ID%Interpolate(X0,Y0)
        RE = REFunc(F0,EX)
        tol = gen_tol
        If ( debug ) Then
           Write ( *, 1 ) '2D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
        End If
        If ( absolute ( F0, EX, tol ) ) Error Stop "2D Cubic Spline interp failed over nodes"
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Cubic Spline interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  EX = Func2(X0,Y0)
  F0 = ID%Interpolate(X0,Y0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '2D Cubic Spline extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "2D Cubic Spline extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "2D Cubic Spline reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 3D Algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  D = '3D'
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Lagrange Linear and Quadratic 3D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Lagrange() ) Error Stop "3D Lagrange set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 ) ) Error Stop "3D Lagrange set function failed"
!
  If ( .not. ID%set_order ( 1, 1, 1 ) ) Error Stop "3D Lagrange set order to 1 failed"
!
  Algo = 'Lagrange order 1'
!
  Do i = 1, NX
     Do j = 1, NY
        Do k = 1, NZ
           X0 = X(i)
           Y0 = Y(j)
           Z0 = Z(k)
           EX = Func3(X0,Y0,Z0)
           F0 = ID%Interpolate(X0,Y0,Z0)
           RE = REFunc(F0,EX)
           tol = gen_tol
           If ( debug ) Then
              Write ( *, 1 ) '3D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
           End If
           If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 1 interp failed over nodes"
        End Do
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  Z0 = Z0I
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = 0.2_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Lagrange order 1 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 1 interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  Z0 = Z0E
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = 0.5_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Lagrange order 1 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 1 extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%set_order ( 2, 2, 2 ) ) Error Stop "3D Lagrange set order to 2 failed"
!
  Algo = 'Lagrange order 2'
!
  Do i = 1, NX
     Do j = 1, NY
        Do k = 1, NZ
           X0 = X(i)
           Y0 = Y(j)
           Z0 = Z(k)
           EX = Func3(X0,Y0,Z0)
           F0 = ID%Interpolate(X0,Y0,Z0)
           RE = REFunc(F0,EX)
           tol = gen_tol
           If ( debug ) Then
              Write ( *, 1 ) '3D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
           End If
           If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 2 interp failed over nodes"
        End Do
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  Z0 = Z0I
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Lagrange order 2 interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 2 interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  Z0 = Z0E
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol * 100.0_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Lagrange order 2 extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Lagrange order 2 extrap with order 2 failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "3D Lagrange reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Linear 3D interpolation (can't extrapolate) with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Linear() ) Error Stop "3D Linear Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 ) ) Error Stop "3D Linear set function failed"
!
  Algo = 'Linear'
!
  Do i = 1, NX
     Do j = 1, NY
        Do k = 1, NZ
           X0 = X(i)
           Y0 = Y(j)
           Z0 = Z(k)
           EX = Func3(X0,Y0,Z0)
           F0 = ID%Interpolate(X0,Y0,Z0)
           RE = REFunc(F0,EX)
           tol = 10.0_rkind
           If ( debug ) Then
              Write ( *, 1 ) '3D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
           End If
           If ( absolute ( F0, EX, tol ) ) Error Stop "3D Linear interp failed over nodes"
        End Do
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  Z0 = Z0I
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = 0.2_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Linear interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Linear interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  Z0 = Z0E
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = 0.5_rkind
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Linear extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, 0.0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Linear extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "3D Linear reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Iterative Polynomial 3D interpolation and extrapolation with increasing indep data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Polynomial() ) Error Stop "3D Polynomial Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 ) ) Error Stop "3D Polynomial set function failed"
!
  Algo = 'Polynomial'
!
  Do i = 1, NX
     Do j = 1, NY
        Do k = 1, NZ
           X0 = X(i)
           Y0 = Y(j)
           Z0 = Z(k)
           EX = Func3(X0,Y0,Z0)
           F0 = ID%Interpolate(X0,Y0,Z0)
           RE = REFunc(F0,EX)
           tol = gen_tol
           If ( debug ) Then
              Write ( *, 1 ) '3D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
           End If
           If ( absolute ( F0, EX, tol ) ) Error Stop "3D Polynomial interp failed over nodes"
        End Do
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  Z0 = Z0I
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Polynomial interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Polynomial interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  Z0 = Z0E
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Polynomial extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Polynomial extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
  Write ( *, * )
!
  If ( .not. ID%reset() ) Error Stop "3D Polynomial reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check Cubic Spline 3D interpolation and extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  If ( .not. ID%set_Algorithm_Cubic_Spline() ) Error Stop "3D Cubic Spline Set algorithm failed"
!
  If ( .not. ID%set_function ( X, Y, Z, F3 ) ) Error Stop "3D Cubic Spline set function failed"
!
  Algo = 'Cubic Spline'
!
  Do i = 1, NX
     Do j = 1, NY
        Do k = 1, NZ
           X0 = X(i)
           Y0 = Y(j)
           Z0 = Z(k)
           EX = Func3(X0,Y0,Z0)
           F0 = ID%Interpolate(X0,Y0,Z0)
           RE = REFunc(F0,EX)
           tol = gen_tol
           If ( debug ) Then
              Write ( *, 1 ) '3D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
           End If
           If ( absolute ( F0, EX, tol ) ) Error Stop "3D Cubic Spline interp failed over nodes"
        End Do
     End Do
  End Do
  Write ( *, 2 ) D, Algo, ' interp     on nodes success with a tolerance ', tol
!
  X0 = X0I
  Y0 = Y0I
  Z0 = Z0I
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Cubic Spline interp: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Cubic Spline interp failed not on a node"
  Write ( *, 2 ) D, Algo, ' interp not on nodes success with a tolerance ', tol
!
  X0 = X0E
  Y0 = Y0E
  Z0 = Z0E
  EX = Func3(X0,Y0,Z0)
  F0 = ID%Interpolate(X0,Y0,Z0)
  RE = REFunc(F0,EX)
  tol = gen_tol
  If ( debug ) Then
     Write ( *, * )
     Write ( *, 1 ) '3D Cubic Spline extrap: ID,EX,RE,X0,Y0,Z0 = ', F0, EX, RE, X0, Y0, Z0
     Write ( *, * )
  End If
  If ( absolute ( F0, EX, tol ) ) Error Stop "3D Cubic Spline extrap failed"
  Write ( *, 2 ) D, Algo, ' extrap not on nodes success with a tolerance ', tol
!
  If ( .not. ID%reset() ) Error Stop "3D Cubic Spline reset failed"
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! All passed
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Print *, "Test passed."
!
1 Format ( a, 6 ( 1pe21.14, 1x ) )
2 Format ( a2, 1x, a16, a, 1pe7.1 )
!
Contains
!
  pure function absolute ( val, expect, tol ) result ( failed )
!
    implicit none
!
    real(KIND=rkind), Intent(in) :: val, expect, tol
    logical                      :: failed
    real(KIND=rkind)             :: re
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
