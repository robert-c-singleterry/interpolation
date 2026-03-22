# Description

This project interpolates a data table by Lagrange in 1D, 2D, or 3D or by Cubic Spline in 1D.

Spline agorithms are modified from ww2.odu.edu/~agodunov/computing/programs/book2/Ch01/spline.f90

IUNI, IBI, and ITRI are from the Langley Math Library for Modern Fortran and modified for use here.  These function need QXZ115, QXZ116, and QXZ117 from the same library.

Extrapolations by both algorithms are highly dubious!  Working on an algorithm that will predict extrapolations better.

# Objects Created

Objects created
- Interpolation_Data

Public functions
- Lagrange_Interpolate ( X0 )
   * X0     - rkind: the X value to interpolate the data over
   * Result - rkind: the interpolation value
- Lagrange_Interpolate ( X0, Y0 )
   * X0     - rkind: the X value to interpolate the data over
   * Y0     - rkind: the Y value to interpolate the data over
   * Result - rkind: the interpolation value
- Lagrange_Interpolate ( X0, Y0, Z0 )
   * X0     - rkind: the X value to interpolate the data over
   * Y0     - rkind: the Y value to interpolate the data over
   * Z0     - rkind: the Z value to interpolate the data over
   * Result - rkind: the interpolation value
- Spline_Interpolate ( X0 )
   * X0     - rkind: the value to interpolate the Spline over
   * Result - rkind: the interpolation value

Public subroutines
- set_function ( X, F )
   * X - rkind, alloc, dimen(:):      the independant data for X and must be in acending order
   * F - rkind, alloc, dimen(:):      the function data
- set_function ( X, Y, F )
   * X - rkind, alloc, dimen(:):      the independant data for X and must be in acending order
   * Y - rkind, alloc, dimen(:):      the independant data for Y and must be in acending order
   * F - rkind, alloc, dimen(:,:):    the function data
- set_function ( X, Y, Z, F )
   * X - rkind, alloc, dimen(:):      the independant data for X and must be in acending order
   * Y - rkind, alloc, dimen(:):      the independant data for Y and must be in acending order
   * Z - rkind, alloc, dimen(:):      the independant data for Z and must be in acending order
   * F - rkind, alloc, dimen(:,:,:):  the function data
- set_order ( IORDER )
   * IORDER - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation
- set_order ( IORDERX, IORDERY )
   * IORDERX - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation for the X data
   * IORDERY - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation for the Y data
- set_order ( IORDERX, IORDERY, IORDERZ )
   * IORDERX - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation for the X data
   * IORDERY - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation for the Y data
   * IORDERZ - ikind: first (=1) or second (=2) order lagrange interpolation/extrapolation for the Z data
- set_Algorithm ( Algorithm )
   * Algorithm - ikind: algorithm to execute:
      - (Interpolation_Data)%Lagrange
      - (Interpolation_Data)%Cubic Spline
- clear ()
  * clears all data and all integration data must be re-input

Public data
- (Interpolation_Data)%Lagrange
- (Interpolation_Data)%Cubic Spline

# Use

```fortran
Use kind_parameters_mod
Use interpolation_data_mod
!
Real(KIND=rkind)                                :: X0=5.0_rkind, Y0=6.0_rkind, Z0=7.0_rkind, F0
Real(KIND=rkind), Allocatable, Dimension(:)     :: X1, X3, Y3, Z3
Real(KIND=rkind), Allocatable, Dimension(:)     :: F1
Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3
!
Type ( Interpolation_Data ) :: ID
!
! Read or generate X3, Y3, Z3, and F3
!
Call ID%set_Algorithm ( ID%Lagrange )
Call ID%set_function ( X3, Y3, Z3, F3 )
Call ID%set_order ( 2, 2, 2 )                ! Second order Lagrangian interpolation/extrapolation
F0 = ID%Lagrange_Interpolate ( X0, Y0, Z0 )
!
Call ID%Clear()
!
! Read or generate X1 and F1
!
Call ID%set_Algorithm ( ID%Cubic_Spline )
Call ID%set_function ( X1, F1 )
F0 = ID%Spline_Interpolate ( X0 )
!
Call ID%Clear()
```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing is used.

# Left to do

1. make first order and second order constants like Lagrang/Cubic_Spline
2. add more interpolation algorithms
   * 2D and 3D cubic splines for example
3. collaspe interpolations into a single algorithm based on the set algorithm
