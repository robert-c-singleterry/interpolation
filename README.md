# Description

This project interpolates a data table by Lagrange in 1D, 2D, or 3D or by Cubic Spline in 1D.

Spline agorithms are modified from ww2.odu.edu/~agodunov/computing/programs/book2/Ch01/spline.f90

IUNI, IBI, and ITRI are from the Langley Math Library for Modern Fortran and modified for use here.  These function need QXZ115, QXZ116, and QXZ117 from the same library.

Extrapolations by both algorithms are highly dubious!  Working on an algorithm that will predict extrapolations better.

# Objects Created

Objects created
- Interpolation_Data

Public functions
- Interpolate ( X0 )
   * X0     - rkind: the X value to interpolate the data over
   * Result - rkind: the interpolation value
- Interpolate ( X0, Y0 )
   * X0     - rkind: the X value to interpolate the data over
   * Y0     - rkind: the Y value to interpolate the data over
   * Result - rkind: the interpolation value
- Interpolate ( X0, Y0, Z0 )
   * X0     - rkind: the X value to interpolate the data over
   * Y0     - rkind: the Y value to interpolate the data over
   * Z0     - rkind: the Z value to interpolate the data over
   * Result - rkind: the interpolation value
- set_function ( X, F )
   * X      - rkind, alloc, dimen(:): the independant data for X and must be in acending order
   * F      - rkind, alloc, dimen(:): the function data
   * Result - log: Success flag
- set_function ( X, Y, F )
   * X      - rkind, alloc, dimen(:): the independant data for X and must be in acending order
   * Y      - rkind, alloc, dimen(:): the independant data for Y and must be in acending order
   * F      - rkind, alloc, dimen(:,:): the function data
   * Result - log: Success flag
- set_function ( X, Y, Z, F )
   * X      - rkind, alloc, dimen(:): the independant data for X and must be in acending order
   * Y      - rkind, alloc, dimen(:): the independant data for Y and must be in acending order
   * Z      - rkind, alloc, dimen(:): the independant data for Z and must be in acending order
   * F      - rkind, alloc, dimen(:,:,:): the function data
   * Result - log: Success flag
- set_order ( IORDERX )
   * IORDERX - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation
   * Result  - log: Success flag
- set_order ( IORDERX, IORDERY )
   * IORDERX - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation for the X data
   * IORDERY - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation for the Y data
   * Result  - log: Success flag
- set_order ( IORDERX, IORDERY, IORDERZ )
   * IORDERX - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation for the X data
   * IORDERY - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation for the Y data
   * IORDERZ - ikind: linear (=1) or quadratic (=2) order lagrange interpolation/extrapolation for the Z data
   * Result  - log: Success flag
- set_Algorithm ( Algorithm )
   * Algorithm - ikind: algorithm to execute (see public data):
      - (Interpolation_Data)%Lagrange
      - (Interpolation_Data)%Cubic Spline
   * Result - log: Success flag
- reset ()
   * Result - log: Success flag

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
! Read/generate X3, Y3, Z3, and F3
!
If ( .not. ID%set_Algorithm ( ID%Lagrange )  .or.  .not. ID%set_function ( X3, Y3, Z3, F3 )  .or.  .not. ID%set_order ( 2, 2, 2 ) ) Then
   F0 = ID%Interpolate ( X0, Y0, Z0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If
!
! Read/generate X1 and F1
!
If ( .not. ID%set_Algorithm ( ID%Cubic_Spline )  .or.  .not. ID%set_function ( X1, F1 ) ) Then
   F0 = ID%Interpolate ( X0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If
```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing is used.

# Left to do

1. make (Interpolation_Data)%Lagrange/Cubic_Spline NOT public data.  get_<constant>?
2. add more interpolation algorithms
   * 2D and 3D cubic splines for example
3. make work for AVX
4. make work for gfortran coarrays (OpenMP)
5. make work for ifx coarrays (MPI)
