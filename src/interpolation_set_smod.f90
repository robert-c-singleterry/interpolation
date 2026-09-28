Submodule ( interpolation_data_mod ) interpolation_set_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the algorithm
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Algorithm
!
     If ( Algorithm .lt. First_Method  .and.  Algorithm .gt. Last_Method ) Then
!
        Write (*,'(a,i1)') 'Invalid Algorithm: ', Algorithm
        Write (*,'(a,i1,a,i1)') '  Must be between ', First_Method, ' and ', Last_Method
        Success = .false.
!
     Else
!
        this%Algorithm = Algorithm
        this%Algo = .true.
        Success = .true.
!
     End If
!
  End Procedure set_Algorithm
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
           this%IPT1 = 1_ikind
           Success = .true.
!
        End If
!
        If ( this%Algorithm .eq. Cubic_Spline ) Then
!
           If ( Allocated ( this%B ) ) Then
              Write ( *, '(a)' ) 'set_function_1: B,C,D for the Cubic Spline algorithm are already allocated'
              Success = .false.
              Return
           Else
              Allocate ( this%B(this%N1), this%C(this%N1), this%D(this%N1) )
              Success = this%CSpline_Coeff ( this%X, this%F1, this%B, this%C, this%D, this%N1 )
           End If
!
        End If
!
        this%Fun = .true.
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
        End If
!
        this%IPT2 = 1_ikind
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
        End If
!
        this%IPT3 = 1_ikind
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
End Submodule interpolation_set_smod
