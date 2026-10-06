Submodule ( interpolation_data_mod ) interpolation_set_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the algorithms
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Algorithm_Lagrange
     this%Algorithm = Lagrange
     this%Algo = .true.
     Success = .true.
  End Procedure set_Algorithm_Lagrange
!
  Module Procedure set_Algorithm_Cubic_Spline
     this%Algorithm = Cubic_Spline
     this%Algo = .true.
     Success = .true.
  End Procedure set_Algorithm_Cubic_Spline
!
  Module Procedure set_Algorithm_Linear
     this%Algorithm = Linear_Interpolation
     this%Algo = .true.
     Success = .true.
  End Procedure set_Algorithm_Linear
!
  Module Procedure set_Algorithm_Polynomial
     this%Algorithm = Iterative_Polynomial
     this%Algo = .true.
     Success = .true.
  End Procedure set_Algorithm_Polynomial
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the 1D data and calculate the Cubic Spline Coefficients if necessary
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function_1
!
     If ( this%Algo ) Then
!
        If ( Size(X) .ne. Size(F) ) Then
!
           Write ( *, '(a)' ) 'set_function_1: X and F(x) sizes do not match'
           Success = .false.
           Return
!
        Else If ( .not. this%Monovariate ( X ) ) Then
!
           Write ( *, '(a)' ) 'set_function_1: X is not monovariate'
           Success = .false.
           Return
!
        Else
!
           this%N1 = Size(X)
!
           If ( Allocated(this%X) ) Then
              Write ( *, '(a)' ) 'set_function_1: X already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%X(this%N1), source=X )
           End If
!
           If ( Allocated(this%F1) ) Then
              Write ( *, '(a)' ) 'set_function_1: F already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%F1(this%N1), Source=F )
           End If
!
           this%IPT1 = 0_ikind
!
        End If
!
        If ( this%Algorithm .eq. Cubic_Spline ) Then
!
           If ( .not. this%Cubic_Spline_1D_Coeff () ) Then
              Write ( *, '(a)' ) 'set_function_1: Cubic Spline 1D Coefficients failed'
              Success = .false.
              Return
           End If
!
        End If
!
        this%Fun = .true.
        Success = .true.
!
     Else
!
        Write ( *,'(a)' ) 'set_function_1: Please call set_Algorithm first'
        Success = .false.
        Return
!
     End If
!
  End Procedure set_function_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the 2D data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function_2
!
     If ( this%Algo ) Then
!
        If ( Size(X) .ne. Size(F,Dim=1)  .and.  Size(Y) .ne. Size(F,Dim=2) ) Then
!
           Write ( *, '(a)' ) 'set_function_2: X/Y and F sizes do not match'
           Success = .false.
           Return
!
        Else If ( .not. this%Monovariate ( X )  .and.  .not. this%Monovariate ( Y ) ) Then
!
           Write ( *, '(a)' ) 'set_function_2, X/Y are not monovariate'
           Success = .false.
           Return
!
        Else
!
           this%N2(1) = Size(X)
!
           If ( Allocated(this%X) ) Then
              Write ( *, '(a)' ) 'set_function_2: X already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%X(this%N2(1)), Source=X )
           End If
!
           this%N2(2) = Size(Y)
!
           If ( Allocated(this%Y) ) Then
              Write ( *, '(a)' ) 'set_function_2: Y already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%Y(this%N2(2)), Source=Y )
           End If
!
           If ( Allocated(this%F2) ) Then
              Write ( *, '(a)' ) 'set_function_2: F already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%F2(this%N2(1),this%N2(2)), Source=F )
           End If
!
           this%IPT2 = 0_ikind
!
        End If
!
        If ( this%Algorithm .eq. Cubic_Spline ) Then
!
           If ( .not. this%Cubic_Spline_2D_Coeff () ) Then
              Write ( *, '(a)' ) 'set_function_2: Cubic Spline 2D Coefficients failed'
              Success = .false.
              Return
           End If
        End If
!
        this%Fun = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_function_2: Please call set_Algorithm first'
        Success = .false.
        Return
!
     End If
!
  End Procedure set_function_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set 3D data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function_3
!
     If ( this%Algo ) Then
!
        If ( Size(X) .ne. Size(F,Dim=1)  .and.  Size(Y) .ne. Size(F,Dim=2)  .and.  Size(Z) .ne. Size(F,Dim=3) ) Then
!
           Write ( *, '(a)' ) 'set_function_3: X/Y/Z and F sizes do not match'
           Success = .false.
           Return
!
        Else If ( .not. this%Monovariate ( X )  .and.  .not. this%Monovariate ( Y )  .and.  .not. this%Monovariate ( Z ) ) Then
!
           Write ( *, '(a)' ) 'set_function_3, X/Y/Z are not monovariate'
           Success = .false.
           Return
!
        Else
!
           this%N3(1) = Size(X)
           If ( Allocated(this%X) ) Then
              Write ( *, '(a)' ) 'set_function_3: X already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%X(this%N3(1)), Source=X )
           End If
!
           this%N3(2) = Size(Y)
           If ( Allocated(this%Y) ) Then
              Write ( *, '(a)' ) 'set_function_3, Y already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%Y(this%N3(2)), Source=Y )
           End If
!
           this%N3(3) = Size(Z)
           If ( Allocated(this%Z) ) Then
              Write ( *, '(a)' ) 'set_function_3, Z already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%Z(this%N3(3)), Source=Z )
           End If
!
           If ( Allocated(this%F3) ) Then
              Write ( *, '(a)' ) 'set_function3, F already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%F3(this%N3(1),this%N3(2),this%N3(3)), Source=F )
           End If
!
           this%IPT3 = 0_ikind
!
        End If
!
        If ( this%Algorithm .eq. Cubic_Spline ) Then
!
           If ( .not. this%Cubic_Spline_3D_Coeff () ) Then
              Write ( *, '(a)' ) 'set_function_3: Cubic Spline 3D Coefficients failed'
              Success = .false.
              Return
           End If
!
        End If
!
        this%Fun = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_function_3: Please call set_Algorithm first'
        Success = .false.
        Return
!
     End If
!
  End Procedure set_function_3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the Lagrange/Linear order for data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_order_1
!
     If ( this%Algo  .and.  this%fun ) Then
!
        If ( this%Algorithm .eq. Lagrange ) Then
!
           If ( ( IORDERX .lt. 1_ikind )  .or.  ( IORDERX .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_1: IORDERX does not equal 1 or 2 for Lagrange'
              Success = .false.
              Return
           End If
!
           this%IORIN = IORDERX
           this%IOREX = IORDERX
!
        Else
!
           Write ( *, '(a)' ) 'set_order_1: do not use for anything but the Lagrange algorithm'
!
        End If
!
        this%Ord = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_order_1: set_algorithm nor set_function was run'
        Success = .false.
!
     End If
!
   End Procedure set_order_1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the Lagrange order for 2D data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_order_2
!
     If ( this%Algo  .and.  this%fun ) Then
!
        If ( this%Algorithm .eq. Lagrange ) Then
!
           If ( ( IORDERX .lt. 1_ikind )  .or.  ( IORDERX .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_2: IORDERX does not equal 1 or 2'
              Success = .false.
              Return
           End If
!
           If ( ( IORDERY .lt. 1_ikind )  .or.  ( IORDERY .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_2: IORDERY does not equal 1 or 2'
              Success = .false.
              Return
           End If
!
           this%IORDER2(1) = IORDERX
           this%IORDER2(2) = IORDERY
!
        Else
!
           Write ( *, '(a)' ) 'set_order_2: do not use for anything but the Lagrange algorithm'
!
        End If
!
        this%Ord = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_order_2: set_algorithm nor set_function was run'
        Success = .false.
!
     End If
!
  End Procedure set_order_2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the Lagrange order for 3D data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_order_3
!
     If ( this%Algo  .and.  this%fun ) Then
!
        If ( this%Algorithm .eq. Lagrange ) Then
!
           If ( ( IORDERX .lt. 1_ikind )  .or.  ( IORDERX .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_3: IORDERX does not equal 1 or 2'
              Success = .false.
              Return
           End If
!
           If ( ( IORDERY .lt. 1_ikind )  .or.  ( IORDERY .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_3: IORDERY does not equal 1 or 2'
              Success = .false.
              Return
           End If
!
           If ( ( IORDERZ .lt. 1_ikind )  .or.  ( IORDERZ .gt. 2_ikind ) ) Then
              Write ( *, '(a)' ) 'set_order_3: IORDERZ does not equal 1 or 2'
              Success = .false.
              Return
           End If
!
           this%IORDER3(1) = IORDERX
           this%IORDER3(2) = IORDERY
           this%IORDER3(3) = IORDERZ
!
        Else
!
           Write ( *, '(a)' ) 'set_order_3: do not use for anything but the Lagrange algorithm'
!
        End If
!
        this%Ord = .true.
        Success = .true.
        Return
!
     Else
!
        Write ( *, '(a)' ) 'set_order_3: set_algorithm nor set_function was run'
        Success = .false.
        Return
!
     End If
!
  End Procedure set_order_3
!
End Submodule interpolation_set_smod
