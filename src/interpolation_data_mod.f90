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
!
    Procedure, Private :: IUNI, IBI, ITRI, CSpline
    Procedure, Private :: CSpline_Coeff, monovariate, QXZ115, QXZ116, QXZ117
!
    Procedure, Public  :: set_algorithm
    Procedure, Public  :: reset
!
    Procedure, Private ::                 set_function_1, set_function_2, set_function_3
    Generic,   Public  :: set_function => set_function_1, set_function_2, set_function_3
!
    Procedure, Private ::                 set_order_1,    set_order_2,    set_order_3
    Generic,   Public  :: set_order    => set_order_1,    set_order_2,    set_order_3
!
    Procedure, Public  :: Interpolate
!
  End type Interpolation_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: Set algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_Algorithm ( this, Algorithm ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: Algorithm
       Logical                                     :: Success
     End Function set_Algorithm
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: Reset and Clear data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function reset ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function reset
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: set function data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_function_1 ( this, X, F ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),                Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: X
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: F
       Logical                                                    :: Success
     End Function set_function_1
!
     Module Function set_function_2 ( this, X, Y, F ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),                  Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:),   Intent(in)    :: X, Y
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(in)    :: F
       Logical                                                      :: Success
     End Function set_function_2
!
     Module Function set_function_3 ( this, X, Y, Z, F ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),                    Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:),     Intent(in)    :: X, Y, Z
       Real(KIND=rkind), Allocatable, Dimension(:,:,:), Intent(in)    :: F
       Logical                                                        :: Success
     End Function set_function_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: set order data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_order_1 ( this, IORDERX ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),  Intent(inout) :: this
       Integer(KIND=ikind),           Intent(in)    :: IORDERX
       Logical                                      :: Success
     End Function set_order_1
!
     Module Function set_order_2 ( this, IORDERX, IORDERY ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),  Intent(inout) :: this
       Integer(KIND=ikind),           Intent(in)    :: IORDERX, IORDERY
       Logical                                      :: Success
     End Function set_order_2
!
     Module Function set_order_3 ( this, IORDERX, IORDERY, IORDERZ ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ),  Intent(inout) :: this
       Integer(KIND=ikind),           Intent(in)    :: IORDERX, IORDERY, IORDERZ
       Logical                                      :: Success
     End Function set_order_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: Interpolate
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Interpolate ( this, X0, Y0, Z0 ) Result ( F0 )
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind), Optional,   Intent(in)    :: Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function Interpolate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: CSpline Interpolation_Data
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
! Private: 1D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function IUNI ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind)                            :: F0
     End Function IUNI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 2D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function IBI ( this, X0, Y0 ) Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0
       Real(KIND=rkind)                            :: F0
     End Function IBI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 3D Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function ITRI ( this, X0, Y0, Z0 ) Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function ITRI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: Support Functions
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function CSpline_Coeff ( this, x, y, b, c, d, n ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),            Intent(in)  :: n
       Real(KIND=rkind), Dimension(n), Intent(in)  :: x, y
       Real(KIND=rkind), Dimension(n), Intent(out) :: b, c, d
       Logical                                     :: Success
     End Function CSpline_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Monovariate ( this, X )  Result ( Is_Mono )
       Implicit None
       Class ( Interpolation_Data ),                Intent(inout) :: this
       Real(KIND=rkind), Allocatable, Dimension(:), Intent(in)    :: X
       Logical                                                    :: Is_Mono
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
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module interpolation_data_mod
