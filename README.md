# Description

This project interpolates up to a 3 dimensional data table by these methods
- Lagrange
- Cubic Spline
- Iterative Polynomial (Aitken-Neville)
- Linear

For Lagrange algorithms are from the Langley Math Library for Modern Fortran and modified for use here (IUNI, IBI, and ITRI - these function use QXZ115, QXZ116, and QXZ117 from the same library).  The cubic spline, iterative polynomial, and linear algorithms are from Google AI.

Extrapolations by ALL algorithms are highly dubious!  However, because of the search algorithm in the Linear algorithms, no extrapolation is currently performed.  This limitation will be expanded soon.

# Objects Created

Objects created
- Interpolation_Data

Public functions
- set_Algorithm_Lagrange ()
   * Result - log: Success flag
- set_Algorithm_Cubic_Spline ()
   * Result - log: Success flag
- set_Algorithm_Linear ()
   * Result - log: Success flag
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
- reset ()
   * Result - log: Success flag

Public data
- none

# Use

```fortran
Use kind_parameters_mod
Use interpolation_data_mod
!
Real(KIND=rkind)                                :: X0=5.0_rkind, Y0=6.0_rkind, Z0=7.0_rkind, F0
Real(KIND=rkind), Allocatable, Dimension(:)     :: X, Y, Z
Real(KIND=rkind), Allocatable, Dimension(:)     :: F1
Real(KIND=rkind), Allocatable, Dimension(:,:)   :: F2
Real(KIND=rkind), Allocatable, Dimension(:,:,:) :: F3
!
Type ( Interpolation_Data ) :: ID
!
! Read/generate X, Y, Z, and F3
!
If ( .not. ID%set_Algorithm_Largrange()  .or.  .not. ID%set_function ( X, Y, Z, F3 )  .or.  .not. ID%set_order ( 2, 2, 2 ) ) Then
   F0 = ID%Interpolate ( X0, Y0, Z0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If
!
! Read/generate X and F1
!
If ( .not. ID%set_Algorithm_Cubic_Spline()  .or.  .not. ID%set_function ( X, F1 ) ) Then
   F0 = ID%Interpolate ( X0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If
!
! Read/generate X, Y, and F2
!
If ( .not. ID%set_Algorithm_Linear()  .or.  .not. ID%set_function ( X, Y, F2 ) ) Then
   F0 = ID%Interpolate ( X0, Y0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If
!
! Read/generate X, Y, Z, and F3
!
If ( .not. ID%set_Algorithm_Polynomial()  .or.  .not. ID%set_function ( X, Y, Z, F3 ) ) Then
   F0 = ID%Interpolate ( X0, Y0, Z0 )
   If ( .not. ID%reset() ) Error Stop "Data reset failed"
End If`
``

# Called Objects

- kind_parameters_mod

# Testing

MathCAD sheets exist for 1D and 2D interpolations.  MathCAD cannot natively handle 3D data.

# Left to do

1. add more interpolation algorithms
2. extend the linear algorithm to extrapolate values
3. make work for AVX
4. make work for gfortran coarrays (OpenMP)
5. make work for ifx coarrays (MPI)
