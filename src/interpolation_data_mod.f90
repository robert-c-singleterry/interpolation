Module interpolation_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: Interpolation_Data
!
  Type Interpolation_Data
     Private
     Integer(KIND=ikind), Public                     :: Lagrange=1, Cubic_Spline=2
     Integer(KIND=ikind)                             :: Algorithm
     Integer(KIND=ikind)                             :: N1, IORIN, IOREX, IPT1
     Integer(KIND=ikind),           Dimension(2)     :: N2, IORDER2, IPT2
     Integer(KIND=ikind),           Dimension(3)     :: N3, IORDER3, IPT3
     Real(KIND=rkind), Allocatable, Dimension(:)     :: X, Y, Z, B, C, D
     Real(KIND=rkind), Allocatable, Dimension(:)     :: F1
     Real(KIND=rkind), Allocatable, Dimension(:,:)   :: F2
     Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3
     Logical                                         :: Fun=.false., Ord=.false., Algo=.false.
  Contains
    Procedure, Private :: IUNI, set_function1, set_order1
    Procedure, Private :: IBI,  set_function2, set_order2
    Procedure, Private :: ITRI, set_function3, set_order3
    Procedure, Private :: CSpline, CSpline_Coeff
    Procedure, Private :: monovariate, QXZ115, QXZ116, QXZ117
!
    Generic,   Public  :: set_function          => set_function1, set_function2, set_function3
    Generic,   Public  :: set_order             => set_order1,    set_order2,    set_order3
    Generic,   Public  :: Lagrange_Interpolate  => IUNI,          IBI,           ITRI
    Generic,   Public  :: Spline_Interpolate    => CSpline
    Procedure, Public  :: set_Algorithm
    Procedure, Public  :: clear
  End type Interpolation_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set Algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_Algorithm ( this, Algorithm )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: Algorithm
    End Subroutine set_Algorithm
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! CSpline Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function CSpline ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ),   Intent(inout) :: this
       Real(KIND=rkind),               Intent(in)    :: X0
       Real(KIND=rkind)                              :: F0
     End Function CSpline
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 1D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_function1 ( this, X, F )
       Implicit None
       Class ( Interpolation_Data ),                Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: X
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: F
     End Subroutine set_function1
!
     Module Subroutine set_order1 ( this, IORDER )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDER
     End Subroutine set_order1
!
     Module Function IUNI ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind)                            :: F0
     End Function IUNI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 2D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_function2 ( this, X, Y, F )
       Implicit None
       Class ( Interpolation_Data ),                  Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:),   Intent(in)    :: X, Y
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(in)    :: F
     End Subroutine set_function2
!
     Module Subroutine set_order2 ( this, IORDERX, IORDERY )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDERX, IORDERY
     End Subroutine set_order2
!
     Module Function IBI ( this, X0, Y0 ) Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0
       Real(KIND=rkind)                            :: F0
     End Function IBI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! 3D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine set_function3 ( this, X, Y, Z, F )
       Implicit None
       Class ( Interpolation_Data ),                    Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:),     Intent(in)    :: X, Y, Z
       Real(KIND=rkind), Allocatable, Dimension(:,:,:), Intent(in)    :: F
     End Subroutine set_function3
!
     Module Subroutine set_order3 ( this, IORDERX, IORDERY, IORDERZ )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDERX, IORDERY, IORDERZ
     End Subroutine set_order3
!
     Module Function ITRI ( this, X0, Y0, Z0 ) Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function ITRI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Clear subprogram
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine clear ( this )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
     End Subroutine clear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Support Functions
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Monovariate ( this, X )  Result ( Is_Mono )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in) :: X
       Logical                                                 :: Is_Mono
     End Function Monovariate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module SUBROUTINE QXZ115(this,IPT,IORDER,S,IL,IR,VAR,N)
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind), Intent(inout) :: IPT
       Integer(KIND=ikind), Intent(in)    :: IORDER, N
       Integer(KIND=ikind), Intent(out)   :: IL, IR
       Real(KIND=rkind),    Intent(in)    :: S, VAR(N) 
     END SUBROUTINE QXZ115
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module SUBROUTINE QXZ116(this,S,VAR,IPOS,NBND)
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind), Intent(in)    :: NBND
       Integer(KIND=ikind), Intent(inout) :: IPOS
       Real(KIND=rkind),    Intent(in)    :: S, VAR(NBND)
     End SUBROUTINE QXZ116
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module SUBROUTINE QXZ117(this,S,VAR1,VAR2,VAR3,Q,IORDER)
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind), Intent(in)  :: IORDER
       Real(KIND=rkind),    Intent(in)  :: S, VAR1, VAR2, VAR3
       Real(KIND=rkind),    Intent(out) :: Q(3)
     End SUBROUTINE QXZ117
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine CSpline_Coeff ( this, x, y, b, c, d, n )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),            Intent(in)  :: n
       Real(KIND=rkind), Dimension(n), Intent(in)  :: x, y
       Real(KIND=rkind), Dimension(n), Intent(out) :: b, c, d
     End Subroutine CSpline_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module interpolation_data_mod
