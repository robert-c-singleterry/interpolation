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
     If ( Allocated(this%X    ) ) Deallocate ( this%X     )
     If ( Allocated(this%Y    ) ) Deallocate ( this%Y     )
     If ( Allocated(this%Z    ) ) Deallocate ( this%Z     )
     If ( Allocated(this%B_1D ) ) Deallocate ( this%B_1D  )
     If ( Allocated(this%C_1D ) ) Deallocate ( this%C_1D  )
     If ( Allocated(this%D_1D ) ) Deallocate ( this%D_1D  )
     If ( Allocated(this%B_2D ) ) Deallocate ( this%B_2D  )
     If ( Allocated(this%C_2D ) ) Deallocate ( this%C_2D  )
     If ( Allocated(this%D_2D ) ) Deallocate ( this%D_2D  )
     If ( Allocated(this%B_3D ) ) Deallocate ( this%B_3D  )
     If ( Allocated(this%C_3D ) ) Deallocate ( this%C_3D  )
     If ( Allocated(this%D_3D ) ) Deallocate ( this%D_3D  )
     If ( Allocated(this%F1   ) ) Deallocate ( this%F1    )
     If ( Allocated(this%F2   ) ) Deallocate ( this%F2    )
     If ( Allocated(this%F3   ) ) Deallocate ( this%F3    )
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
           Dimen = 1
           If ( Present ( Y0 ) ) Then
              Y = Y0
              Dimen = 2
           End If
           If ( Present ( Z0 ) ) Then
              Z = Z0
              Dimen = 3
           End If
           If ( Dimen .eq. 1 ) F0 = this%Cubic_Spline_1D ( X       )
           If ( Dimen .eq. 2 ) F0 = this%Cubic_Spline_2D ( X, Y    )
           If ( Dimen .eq. 3 ) F0 = this%Cubic_Spline_3D ( X, Y, Z )
!
! Linear
!
        Else If ( this%Algorithm .eq. Linear_Interpolation ) Then
!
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
           If ( Dimen .eq. 1 ) F0 = this%Linear    ( X       )
           If ( Dimen .eq. 2 ) F0 = this%BiLinear  ( X, Y    )
           If ( Dimen .eq. 3 ) F0 = this%TriLinear ( X, Y, Z )
!
! Iterative Polynomial (Aitken-Neville Algorithm)
!
        Else If ( this%Algorithm .eq. Iterative_Polynomial ) Then
!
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
           If ( Dimen .eq. 1 ) F0 = this%Aitken_Neville_1D ( X       )
           If ( Dimen .eq. 2 ) F0 = this%Aitken_Neville_2D ( X, Y    )
           If ( Dimen .eq. 3 ) F0 = this%Aitken_Neville_3D ( X, Y, Z )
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
