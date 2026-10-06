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
!
     Private
!
!
     Integer(KIND=ikind)                             :: Algorithm
     Integer(KIND=ikind)                             :: N1, IORIN, IOREX, IPT1
     Integer(KIND=ikind),           Dimension(2)     :: N2, IORDER2, IPT2
     Integer(KIND=ikind),           Dimension(3)     :: N3, IORDER3, IPT3
     Real(KIND=rkind), Allocatable, Dimension(:)     :: X, Y, Z
     Real(KIND=rkind), Allocatable, Dimension(:)     :: F1, B_1D, C_1D, D_1D
     Real(KIND=rkind), Allocatable, Dimension(:,:)   :: F2, B_2D, C_2D, D_2D
     Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3, B_3D, C_3D, D_3D
     Logical                                         :: Fun=.false., Ord=.false., Algo=.false.
!
  Contains
!
    Procedure, Public  :: Interpolate
!
    Procedure, Public  :: set_algorithm_Lagrange
    Procedure, Public  :: set_algorithm_Cubic_Spline
    Procedure, Public  :: set_algorithm_Linear
    Procedure, Public  :: set_algorithm_Polynomial
!
    Procedure, Public  :: reset
    Procedure, Private :: monovariate
!
    Procedure, Private ::                 set_function_1, set_function_2, set_function_3
    Generic,   Public  :: set_function => set_function_1, set_function_2, set_function_3
!
! Lagrange Algorithm
!
    Procedure, Private :: IUNI, IBI, ITRI
    Procedure, Private ::                 set_order_1,    set_order_2,    set_order_3
    Generic,   Public  :: set_order    => set_order_1,    set_order_2,    set_order_3
!
! Cubic Spline Algorithm
!
    Procedure, Private :: Cubic_Spline_1D_Coeff, Cubic_Spline_2D_Coeff, Cubic_Spline_3D_Coeff
    Procedure, Private :: Cubic_Spline_1D,       Cubic_Spline_2D,       Cubic_Spline_3D
!
! Linear Algorithm
!
    Procedure, Private :: Linear, Bilinear, TriLinear
!
! Iterative Polynomial (Aitken-Neville) Algorithm
!
    Procedure, Private :: Aitken_Neville_1D, Aitken_Neville_2D, Aitken_Neville_3D
!
  End type Interpolation_Data
!
  Integer(KIND=ikind), Parameter :: Lagrange=1, Cubic_Spline=2, Linear_Interpolation=3, Iterative_Polynomial=4
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Public: Set algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_Algorithm_Lagrange ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function set_Algorithm_Lagrange
!
     Module Function set_Algorithm_Cubic_Spline ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function set_Algorithm_Cubic_Spline
!
     Module Function set_Algorithm_Linear ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function set_Algorithm_Linear
!
     Module Function set_Algorithm_Polynomial ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function set_Algorithm_Polynomial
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
! Public: set order data for Lagrange
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function set_order_1 ( this, IORDERX ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDERX
       Logical                                     :: Success
     End Function set_order_1
!
     Module Function set_order_2 ( this, IORDERX, IORDERY ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDERX, IORDERY
       Logical                                     :: Success
     End Function set_order_2
!
     Module Function set_order_3 ( this, IORDERX, IORDERY, IORDERZ ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Integer(KIND=ikind),          Intent(in)    :: IORDERX, IORDERY, IORDERZ
       Logical                                     :: Success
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
! Private: 1D Lagrange Interpolation_Data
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
! Private: 2D Lagrange Interpolation_Data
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
! Private: 3D Lagrange Interpolation_Data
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
! Private: 1D Cubic Spline Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_1D ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind)                            :: F0
     End Function Cubic_Spline_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 2D Cubic Spline Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_2D ( this, X0, Y0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0
       Real(KIND=rkind)                            :: F0
     End Function Cubic_Spline_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 3D Cubic Spline Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_3D ( this, X0, Y0, Z0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function Cubic_Spline_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: Linear Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Linear ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind)                            :: F0
     End Function Linear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: BiLinear Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function BiLinear ( this, X0, Y0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0
       Real(KIND=rkind)                            :: F0
     End Function BiLinear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: TriLinear Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function TriLinear ( this, X0, Y0, Z0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function TriLinear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 1D Iterative Polynomial Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Aitken_Neville_1D ( this, X0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0
       Real(KIND=rkind)                            :: F0
     End Function Aitken_Neville_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 2D Iterative Polynomial Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Aitken_Neville_2D ( this, X0, Y0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0
       Real(KIND=rkind)                            :: F0
     End Function Aitken_Neville_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 3D Iterative Polynomial Interpolation_Data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Aitken_Neville_3D ( this, X0, Y0, Z0 )  Result ( F0 )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Real(KIND=rkind),             Intent(in)    :: X0, Y0, Z0
       Real(KIND=rkind)                            :: F0
     End Function Aitken_Neville_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 1D Cubic Spline Coefficients
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_1D_Coeff ( this ) Result ( success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function Cubic_Spline_1D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 2D Cubic Spline Coefficients
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_2D_Coeff ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function Cubic_Spline_2D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: 3D Cubic Spline Coefficients
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Function Cubic_Spline_3D_Coeff ( this ) Result ( Success )
       Implicit None
       Class ( Interpolation_Data ), Intent(inout) :: this
       Logical                                     :: Success
     End Function Cubic_Spline_3D_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Private: Determine if the data in monovarient (usually the X,Y, and/or Z axis data)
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
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module interpolation_data_mod
