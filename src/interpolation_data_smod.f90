Submodule ( interpolation_data_mod ) interpolation_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Determine if passed data is monovarient
!****************************************************************************************************
!
  Module Procedure Monovariate
    Integer(KIND=ikind) :: i, N
    Is_Mono = .true.
    N = Size(X)
    Do i = 2, N
       If ( X(i) .le. X(i-1) ) Then
          Is_Mono = .false.
          Exit
       End If
    End Do
  End Procedure Monovariate
!
!****************************************************************************************************
! Clear allocated memory
!****************************************************************************************************
!
  Module Procedure reset
     this%Algorithm = 0_ikind
     this%N1        = 0_ikind
     this%N2        = 0_ikind
     this%N3        = 0_ikind
     this%IORIN     = 0_ikind
     this%IOREX     = 0_ikind
     this%IORDER2   = 0_ikind
     this%IORDER3   = 0_ikind
     this%IPT1      = 0_ikind
     this%IPT2      = 0_ikind
     this%IPT3      = 0_ikind
     If ( Allocated(this%X ) ) Deallocate ( this%X  )
     If ( Allocated(this%Y ) ) Deallocate ( this%Y  )
     If ( Allocated(this%Z ) ) Deallocate ( this%Z  )
     If ( Allocated(this%B ) ) Deallocate ( this%B  )
     If ( Allocated(this%C ) ) Deallocate ( this%C  )
     If ( Allocated(this%D ) ) Deallocate ( this%D  )
     If ( Allocated(this%F1) ) Deallocate ( this%F1 )
     If ( Allocated(this%F2) ) Deallocate ( this%F2 )
     If ( Allocated(this%F3) ) Deallocate ( this%F3 )
     this%Fun       = .false.
     this%Ord       = .false.
     this%Algo      = .false.
     Success        = .true.
  End Procedure reset
!
!****************************************************************************************************
! Main Interpolation Routine
!****************************************************************************************************
!
  Module Procedure Interpolate
!
     Integer(KIND=ikind) :: Dimen
     Real(KIND=rkind)    :: X, Y, Z
!
     If ( this%Algo  .and.  this%Fun ) Then
!
        If      ( this%Algorithm .eq. Lagrange     ) Then
!
! Lagrange
!
           If ( this%Ord ) Then
              X = X0
              Dimen = 1
              If ( Present ( Y0 ) ) Then
                 Y = Y0
                 Dimen = 2
              End If
              If ( Present ( Z0 ) ) Then
                 Z = Z0
                 Dimen = 3
              End If
              If ( Dimen .eq. 1 ) F0 = this%IUNI ( X       )
              If ( Dimen .eq. 2 ) F0 = this%IBI  ( X, Y    )
              If ( Dimen .eq. 3 ) F0 = this%ITRI ( X, Y, Z )
           Else
              Error Stop "Interpolate: Lagrange Order values have not been set, use set_order first"
           End If
!
! Cubic Spline
!
        Else If ( this%Algorithm .eq. Cubic_Spline ) Then
!
           X = X0
           F0 = this%CSpline ( X )
!
! Polynomial
!
        Else If ( this%Algorithm .eq. Polynomial ) Then
!
           Error Stop "Interpolation: The Polynomial (to include linear) algorithm has not been implemented"
!
! BiLinear
!
        Else If ( this%Algorithm .eq. BiLinear ) Then
!
           Error Stop "Interpolation: The BiLinear algorithmhas not been implemented"
!
! BiCubic
!
        Else If ( this%Algorithm .eq. BiCubic ) Then
!
           Error Stop "Interpolation: The BiCubic algorithm has not been implemented"
!
! Radial Basis Functions
!
        Else If ( this%Algorithm .eq. RBF ) Then
!
           Error Stop "Interpolation: The Radial Basis Function algorithm has not been implemented"
!
! Hermit
!
        Else If ( this%Algorithm .eq. Hermit ) Then
!
           Error Stop "Interpolation: The Hermite algorithm has not been implemented"
!
! Trigonometric
!
        Else If ( this%Algorithm .eq. Trigonometric ) Then
!
           Error Stop "Interpolation: The Trigonometric algorithm has not been implemented"
!
! User based functions
!
        Else If ( this%Algorithm .eq. User_Function ) Then
!
           Error Stop "Interpolation: The Function algorithm has not been implemented"
!
        End If
!
     Else
        Error Stop "Interpolate: Algorithm or Function values have not been set, use set_algorithm and then set_function first"
     End If
!
  End    Procedure Interpolate
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_data_smod
