Submodule ( interpolation_data_mod ) interpolation_data_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Algorithms from: ww2.odu.edu/~agodunov/computing/programs/book2/Ch01/spline.f90
!****************************************************************************************************
!
  Module Procedure CSpline
!
!======================================================================
! function ispline evaluates the cubic spline interpolation at point z
! ispline = y(i)+b(i)*(u-x(i))+c(i)*(u-x(i))**2+d(i)*(u-x(i))**3
! where  x(i) <= X0 <= x(i+1)
!----------------------------------------------------------------------
! input:
!   X0      = the abscissa at which the spline is to be evaluated
!   b, c, d = arrays of spline coefficients computed by spline
! output:
!   ispline = interpolated value at point u
!=======================================================================
!
    Integer(KIND=ikind) :: i, j, k
    Real(KIND=rkind)    :: dx
!
!  binary search for for i, such that x(i) <= u <= x(i+1)
!
    i = 1_ikind
    j = this%N1 + 1_ikind
!
    Do While ( j .gt. i+1_ikind )
       k = (i+j)/2_ikind
       If ( X0 .lt. this%X(k) ) Then
          j = k
       Else
          i = k
       End If
    End Do
!
!  evaluate spline interpolation
!
    dx = X0 - this%X(i)
    F0 = this%F1(i) + dx * ( this%B(i) + dx * (this%C(i) + dx*this%D(i)) )
!
  End Procedure CSpline
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Function IUNI uses a 1st or 2nd order Lagrangian interpolation or extrapolation (IORDER)
!     for a monovariate function F(X)
!
! Call ID%set_function ( X, F )
! Call ID%set_order ( IORDER )
! F0 = ID%Interpolate ( X0 )
! Call ID%clear ( )
!
! This is modified version of IUNI from Langley Math Library for Modern Fortran
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure IUNI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Integers
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: IOR, IEX, L
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Reala and Real arrays
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Real(KIND=rkind)    :: FACT, V1, V2, V3, YY1, YY2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! All initialized
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( .not. this%Fun ) Then
        Error Stop "Abort IUNI, Functions not initialized - Call this%set_function ( X, F )"
     End If
!
     If ( .not. this%Ord ) Then
        Error Stop "Abort IUNI, Order not initialized -  Call this%set_order ( IORDER )"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Are there enough points in X to work
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( this%N1-1_ikind .lt. this%IORIN ) Then
        Error Stop "Abort IUNI, not enough grid points to effect interpolation algorithm"
     End If
!
     If ( this%N1-1_ikind .lt. this%IOREX ) Then
        Error Stop "Abort IUNI, not enough grid points to effect extrapolation algorithm"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search for this%IPT1 out of bounds
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( this%IPT1 .lt. 1_ikind ) this%IPT1 = 1_ikind
     If ( this%IPT1 .gt. this%N1 ) this%IPT1 = this%N1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Initialize order to extrapolation order
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     IOR = this%IOREX
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check for extrapolation (we are extrapolting if IEX = 0)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     IEX = 1_ikind
     If      ( X0 .le. this%X(1)     ) Then
        this%IPT1 = 1_ikind
        IEX = 0_ikind
     Else If ( X0 .ge. this%X(this%N1) ) Then
        this%IPT1 = this%N1 - 1_ikind
        IEX = 0_ikind
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Do search algorithm to find this%IPT1 if we are not extrapolating (IEX = 1)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( IEX .eq. 1_ikind ) Then
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set order to interpolation order
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
        IOR = this%IORIN
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! If X0 > X(this%IPT1) => Forward search - this returns this%IPT1 after X, so reduce this%IPT1 after the search
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
        If ( X0 .gt. this%X(this%IPT1) ) Then
!
           Do While ( X0 .gt. this%X(this%IPT1) )
              this%IPT1 = this%IPT1 + 1_ikind
           End Do
           this%IPT1 = this%IPT1 - 1_ikind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! If X0 <= X(this%IPT1) => Backward search - this returns this%IPT1 before X
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
        Else
!
           Do While ( X0 .lt. this%X(this%IPT1) )
              this%IPT1 = this%IPT1 - 1_ikind
           End Do
!
        End If
!
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Initialize output
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     F0 = 0.0_rkind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For linear interpolation/extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( IOR .eq. 1_ikind ) Then
!
        FACT = ( X0 - this%X(this%IPT1) ) / ( this%X(this%IPT1+1) - this%X(this%IPT1) )
        F0   = this%F1(this%IPT1) + ( this%F1(this%IPT1+1) - this%F1(this%IPT1) ) * FACT
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! For quadratic interpolation/extrapolation
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Else If ( IOR .eq. 2_ikind ) Then
!
        L = this%IPT1 - 1_ikind
        If ( ( this%IPT1 .gt. 1_ikind )  .and.  ( this%IPT1 .lt. this%N1-1_ikind ) ) Then
           If ( (X0-this%X(this%IPT1-1) ) .ge. (this%X(this%IPT1+2)-X0) ) L = this%IPT1
        End If
        If ( L .lt. 1_ikind ) L = 1_ikind
        If ( L .gt. this%N1-2_ikind) L = this%N1 - 2_ikind
!
        V1 = this%X(L)   - X0
        V2 = this%X(L+1) - X0
        V3 = this%X(L+2) - X0
!
        YY1 = ( this%F1(L)   * V2  - this%F1(L+1) * V1 ) / ( this%X(L+1) - this%X(L)   )
        YY2 = ( this%F1(L+1) * V3  - this%F1(L+2) * V2 ) / ( this%X(L+2) - this%X(L+1) )
!
        F0  = ( YY1          * V3  - YY2          * V1 ) / ( this%X(L+2) - this%X(L)   )
!
     End If
!
  End Procedure IUNI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Function IBI uses a 1st or 2nd order Lagrangian interplation and extrapolation (IORDER)
!     for a bi-variate function F(X,Y)
!
! Call ID%setfunction ( X, Y, F )
! Call ID%set_order ( IORDERX, IORDERY )
! F0 = ID%Interpolate ( X0, Y0 )
! Call ID%clear ( )
!     
! This is an updated/modified version of IBI taken from LaRC math library
!
! Required subroutines: QXZ115, QXZ116, QXZ117
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure IBI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Integers
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: i, j, LL, LR, KL, KR, KP1, LP1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Reals
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Real(KIND=rkind) ::  SUM, P(3), S(3)
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! All initialized
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( .not. this%Fun ) Then
        Error Stop "Abort IBI, Functions not initialized - Call this%set_function ( X, Y, F )"
     End If
!
     If ( .not. this%Ord ) Then
        Error Stop "Abort IBI, Order not initialized -  Call this%set_order ( IORDERX, IORDERY )"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check to make sure there's enough grid points     
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( this%N2(1)-1_ikind .lt. this%IORDER2(1) ) Then
        Error Stop "Abort IBI, not enough X grid points to effect algorithm"
     End If
!
     If ( this%N2(2)-1_ikind .lt. this%IORDER2(2) ) Then
        Error Stop "Abort IBI, not enough Y grid points to effect algorithm"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for X variable     
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL this%QXZ116 ( X0, this%X, this%IPT2(1), this%N2(1) ) 
     CALL this%QXZ115 ( this%IPT2(1), this%IORDER2(1), X0, LL, LR, this%X, this%N2(1) )
     CALL this%QXZ117 ( X0, this%X(LR), this%X(LL+1), this%X(LL), S, this%IORDER2(1) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Y variable      
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL this%QXZ116 ( Y0, this%Y, this%IPT2(2), this%N2(2) ) 
     CALL this%QXZ115 ( this%IPT2(2), this%IORDER2(2), Y0, KL, KR, this%Y, this%N2(2) )
     CALL this%QXZ117 ( Y0, this%Y(KR), this%Y(KL+1), this%Y(KL), P, this%IORDER2(2) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Initialize output
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     F0 = 0.0_rkind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Loop over coefficients and compute sum
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     KP1 = 0_ikind
     Do j = KL, KR
        KP1 = KP1 + 1_ikind
        SUM = 0.0_rkind
        LP1 = 0_ikind
        Do i = LL, LR
           LP1 = LP1 + 1_ikind
           SUM = SUM + S(LP1) * this%F2(i,j)
        End Do
        F0 = F0 + SUM * P(KP1)
     End Do
!
  End Procedure IBI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Function ITRI uses a 1st or 2nd order Lagrangian interplation and extrapolation (IORDER)
!     for a tri-variate function F(X,Y,Z)
!
! Call ID%set_function ( X, Y, Z , F )
! Call ID%set_order ( IORDERX, IORDERY, IORDERZ )
! F0 = ID%Interpolate ( X0, Y0, Z0 )
! Call ID%clear ( )
!     
! This is a modified/updated version of ITRI taken from LaRC math library
!
!Required subroutines: QXZ115, QXZ116, QXZ117
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure ITRI
! 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Integers
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: LL, LR, KL, KR, ML, MR, MP1, KP1, LP1, JP1, IP1, i, j, k
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Reals
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Real(KIND=rkind) :: SUMY, SUMZ, P(3), S(3), R(3)
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! All initialized
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( .not. this%Fun ) Then
        Error Stop "Abort ITRI, Functions not initialized - Call this%set_function ( X, Y, Z, F )"
     End If
!
     If ( .not. this%Ord ) Then
        Error Stop "Abort ITRI, Order not initialized -  Call this%set_order ( IORDERX, IORDERY, IORDERZ )"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Check to make sure there's enough grid points     
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( this%N3(1)-1_ikind .lt. this%IORDER3(1) ) Then
        Error Stop "Abort ITRI, not enough X grid points to effect algorithm"
     End If
!
     If ( this%N3(2)-1_ikind .lt. this%IORDER3(2) ) Then
        Error Stop "Abort ITRI, not enough Y grid points to effect algorithm"
     End If
!
     If ( this%N3(3)-1_ikind .lt. this%IORDER3(3) ) Then
        Error Stop "Abort ITRI, not enough Z grid points to effect algorithm"
     End If
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for X variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL this%QXZ116 ( X0, this%X, this%IPT3(1), this%N3(1) ) 
     CALL this%QXZ115 ( this%IPT3(1), this%IORDER3(1), X0, KL, KR, this%X, this%N3(1) ) 
     CALL this%QXZ117 ( X0, this%X(KR),this%X(KL+1), this%X(KL), S, this%IORDER3(1) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Y variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL this%QXZ116 ( Y0, this%Y, this%IPT3(2), this%N3(2) ) 
     CALL this%QXZ115 ( this%IPT3(2), this%IORDER3(2), Y0, LL, LR, this%Y, this%N3(2) ) 
     CALL this%QXZ117 ( Y0, this%Y(LR), this%Y(LL+1), this%Y(LL), P, this%IORDER3(2) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Z variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL this%QXZ116 ( Z0, this%Z, this%IPT3(3), this%N3(3) ) 
     CALL this%QXZ115 ( this%IPT3(3), this%IORDER3(3), Z0, ML, MR, this%Z, this%N3(3) ) 
     CALL this%QXZ117 ( Z0, this%Z(MR), this%Z(ML+1), this%Z(ML), R, this%IORDER3(3) ) 
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Initialize output
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     F0 = 0.0_rkind
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Loop over coefficients and compute sum
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     KP1 = 0_ikind
     Do k = ML, MR
        KP1 = KP1 + 1_ikind
        SUMY = 0.0_rkind
        JP1 = 0_ikind
        Do j = LL, LR
           JP1 = JP1 + 1_ikind
           SUMZ = 0.0_rkind
           IP1 = 0_ikind
           Do i = KL, KR 
              IP1 = IP1 + 1_ikind
              SUMZ = SUMZ + S(IP1) * this%F3(i,j,k)
           End Do
           SUMY = SUMY + SUMZ * P(JP1) 
        End Do
        F0 = F0 + SUMY * R(KP1) 
     End Do
!
  End Procedure ITRI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Algorithm accessor
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Algorithm
     If ( Algorithm .lt. this%Lagrange  .and.  Algorithm .gt. this%Cubic_Spline ) Then
        Write (*,'(a,i1)') 'Invalid Algorithm: ', Algorithm
        Write (*,'(a,i1,a,i1)') '  Must be between ', this%Lagrange, ' and ', this%Cubic_Spline
        Error Stop "Abort set_Algorithm"
     Else
        this%Algorithm = Algorithm
     End If
     this%Algo = .true.
  End Procedure set_Algorithm
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Interpolation_Data_1D accessors
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function1
     If ( this%Algo ) Then
        If ( Size(X) .ne. Size(F) ) Then
           Error Stop "Abort set_function1, X and F sizes do not match"
        Else If ( .not. this%Monovariate ( X ) ) Then
           Error Stop "Abort set_function1, X is not monovariate"
        Else
           this%N1 = Size(X)
           If ( Allocated(this%X) ) Then
              Error Stop "Abort set_function1, X already allocated"
           Else
              Allocate ( this%X(this%N1), Source=X )
           End If
           If ( Allocated(this%F1) ) Then
              Error Stop "Abort set_function1, F already allocated"
           Else
              Allocate ( this%F1(this%N1), Source=F )
           End If
        End If
        If ( this%Algorithm .eq. this%Cubic_Spline ) Then
           If ( Allocated ( this%B ) ) Then
              Error Stop "Abort set_function1, B,C,D for the Cubic Spline algorithm are already allocated"
           Else
              Allocate ( this%B(this%N1), this%C(this%N1), this%D(this%N1) )
              Call this%CSpline_Coeff ( this%X, this%F1, this%B, this%C, this%D, this%N1 )
           End If
        End If
        this%IPT1 = 1_ikind
        this%Fun = .true.
     Else
        Error Stop "Abort set_function1, Please call set_Algorithm first"
     End If
  End Procedure set_function1
!
  Module Procedure set_order1
     If ( ( IORDER .ne. 1_ikind )  .and.  ( IORDER .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order1, IORDER does not equal 1 or 2"
     Else
        this%IORIN = IORDER
        this%IOREX = IORDER
     End If
     this%Ord = .true.
   End Procedure set_order1
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Interpolation_Data_2D accessors
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function2
     If ( Size(X) .ne. Size(F,Dim=1)  .and.  Size(Y) .ne. Size(F,Dim=2) ) Then
        Error Stop "Abort set_function2, X/Y and F sizes do not match"
     Else If ( .not. this%Monovariate ( X )  .and.  .not. this%Monovariate ( Y ) ) Then
        Error Stop "Abort set_function2, X/Y are not monovariate"
     Else
        this%N2(1) = Size(X)
        If ( Allocated(this%X) ) Then
           Error Stop "Abort set_function2, X already allocated"
        Else
           Allocate ( this%X(this%N2(1)), Source=X )
        End If
        this%N2(2) = Size(Y)
        If ( Allocated(this%Y) ) Then
           Error Stop "Abort set_function2, Y already allocated"
        Else
           Allocate ( this%Y(this%N2(2)), Source=Y )
        End If
        If ( Allocated(this%F2) ) Then
           Error Stop "Abort set_function2, F already allocated"
        Else
           Allocate ( this%F2(this%N2(1),this%N2(2)), Source=F )
        End If
     End If
     this%IPT2 = 1_ikind
     this%Fun = .true.
  End Procedure set_function2
!
  Module Procedure set_order2
     If ( ( IORDERX .ne. 1_ikind )  .and.  ( IORDERX .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order2, IORDERX does not equal 1 or 2"
     End If
     If ( ( IORDERY .ne. 1_ikind )  .and.  ( IORDERY .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order2, IORDERY does not equal 1 or 2"
     End If
     this%IORDER2(1) = IORDERX
     this%IORDER2(2) = IORDERY
     this%Ord = .true.
  End Procedure set_order2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Interpolation_Data_3D accessors
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_function3
     If ( Size(X) .ne. Size(F,Dim=1)  .and.  Size(Y) .ne. Size(F,Dim=2)  .and.  Size(Z) .ne. Size(F,Dim=3) ) Then
        Error Stop "Abort set_function3, X/Y/Z and F sizes do not match"
     Else If ( .not. this%Monovariate ( X )  .and.  .not. this%Monovariate ( Y )  .and.  .not. this%Monovariate ( Z ) ) Then
        Error Stop "Abort set_function3, X/Y/Z are not monovariate"
     Else
        this%N3(1) = Size(X)
        If ( Allocated(this%X) ) Then
           Error Stop "Abort set_function3, X already allocated"
        Else
           Allocate ( this%X(this%N3(1)), Source=X )
        End If
        this%N3(2) = Size(Y)
        If ( Allocated(this%Y) ) Then
           Error Stop "Abort set_function3, Y already allocated"
        Else
           Allocate ( this%Y(this%N3(2)), Source=Y )
        End If
        this%N3(3) = Size(Z)
        If ( Allocated(this%Z) ) Then
           Error Stop "Abort set_function3, Z already allocated"
        Else
           Allocate ( this%Z(this%N3(3)), Source=Z )
        End If
        If ( Allocated(this%F3) ) Then
           Error Stop "Abort set_function3, F already allocated"
        Else
           Allocate ( this%F3(this%N3(1),this%N3(2),this%N3(3)), Source=F )
        End If
     End If
     this%IPT3 = 1_ikind
     this%Fun = .true.
  End Procedure set_function3
!
  Module Procedure set_order3
     If ( ( IORDERX .ne. 1_ikind )  .and.  ( IORDERX .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order3, IORDERX does not equal 1 or 2"
     End If
     If ( ( IORDERY .ne. 1_ikind )  .and.  ( IORDERY .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order3, IORDERY does not equal 1 or 2"
     End If
     If ( ( IORDERZ .ne. 1_ikind )  .and.  ( IORDERZ .ne. 2_ikind ) ) Then
        Error Stop "Abort set_order3, IORDERZ does not equal 1 or 2"
     End If
     this%IORDER3(1) = IORDERX
     this%IORDER3(2) = IORDERY
     this%IORDER3(3) = IORDERZ
     this%Ord = .true.
  End Procedure set_order3
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Clear allocated memory
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure clear
     If ( Allocated(this%B)  ) Deallocate ( this%B  )
     If ( Allocated(this%C)  ) Deallocate ( this%C  )
     If ( Allocated(this%D)  ) Deallocate ( this%D  )
     If ( Allocated(this%X)  ) Deallocate ( this%X  )
     If ( Allocated(this%Y)  ) Deallocate ( this%Y  )
     If ( Allocated(this%Z)  ) Deallocate ( this%Z  )
     If ( Allocated(this%F1) ) Deallocate ( this%F1 )
     If ( Allocated(this%F2) ) Deallocate ( this%F2 )
     If ( Allocated(this%F3) ) Deallocate ( this%F3 )
  End Procedure clear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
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
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure QXZ115
!
! Subroutine QXZ115 decides indices of VAR array to use 
!	in interpolation expression
!
!	IPT (Input) - Nearest neighbor index of VAR array to S
!	IORDER (Input) - Interpolation order
!	S (Input) - Value to interpolate at
!	IL (Output) - Lower (left) index to use in interpolation expression
!	IR (Output) - Upper (right) index to use in interpolation expression
!	VAR (Input) - Variable array
!	N (Input) - Number of elements in VAR array
!
! This is an updated version of QXZ115 taken from LaRC math library
!
! Lower bound case
    IF (S.LE.VAR(2_ikind)) THEN
       IL = 1_ikind
!
! Upper bound case
    ELSE IF (S.GE.VAR(N-1_ikind)) THEN
       IL = N - IORDER
!
! All other cases
    ELSE
       IL = IPT
       IF (S.LE.VAR(IPT)) IL = IL-1_ikind
       IF (IORDER.EQ.2_ikind) THEN
          IF (ABS(S-VAR(IL-1_ikind)).LT.ABS(S-VAR(IL+2_ikind))) IL = IL - 1_ikind
       END IF
!
! End main if
    END IF
!
! Upper (right) index is always lower (left) index plus IORDER
    IR = IL + IORDER
!
  END Procedure QXZ115
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure QXZ116
!
! Subroutien QXZ116 is search algorithm to determine 
!	nearest grid point in VAR array to S value
!
!	S (Input) - Value to interpolate at
!	VAR (Input) - Independent variable array
!	IPOS (Input/Output) - Starting and ending index in VAR array closest to S
!	NBND (Input) - Number of grid points in VAR
!
!   	This is an updated version of QXZ116 taken from LaRC math library
!
! Integers and Reals
    Integer(KIND=ikind) :: ILO, IHI, IMID
!
! Make sure IPOS is within bounds
    IF (IPOS.LT.1_ikind) IPOS = 1_ikind
    IF (IPOS.GT.NBND) IPOS = NBND
!
! Check for equality
    IF (S.EQ.VAR(IPOS)) RETURN
!
! Low extrapolation case
    IF (S.LE.VAR(1_ikind)) THEN
       IPOS = 1_ikind
!
! High extrapolation case      
    ELSE IF (S.GE.VAR(NBND)) THEN
       IPOS = NBND
!
! All other cases require search algorithm (binary search algorithm)
    ELSE 
       IF (S.GT.VAR(IPOS)) THEN
          ILO = IPOS
          IHI = NBND
       ELSE 
          ILO = 1_ikind
          IHI = IPOS
       END IF
       DO WHILE (ILO.LE.IHI) 
          IMID = (ILO + IHI) / 2_ikind
          IF (S.LT.VAR(IMID)) THEN
             IHI = IMID - 1_ikind
          ELSE
             ILO = IMID + 1_ikind
          END IF
       END DO
       IPOS = IHI
       IF ((VAR(ILO)-S).LT.(S-VAR(IHI))) IPOS = ILO
    END IF
!
  End Procedure QXZ116
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure QXZ117
!
! Subroutine QXZ117 calculates the Lagrangian coefficients
!	for 1st or 2nd order interpolation.
!
!	S (Input) - Value to interpolate at
!	VAR1 (Input) - Lower independent grid value
!	VAR2 (Input) - Middle indepndent grid value
!	VAR3 (Input) - Upper independent grid value
!	Q (Output) - Lagrangian coefficients
!	IORDER (Input) - Interpolation order
!
! This is an updated version of QXZ117 taken from LaRC math library
!
! Integers and Reals 
    Real(KIND=rkind) :: T1, T2, T3
!
! For linear interpolation
    IF (IORDER.EQ.1_ikind) THEN
       T1 = VAR3 - VAR1
       T2 = S - VAR1
       T3 = S - VAR3
       Q(1)=  T2 / T1
       Q(2)= -T3 / T1
!
! For quadratic interpolation
    ELSE 
       T1 = S - VAR2
       T2 = S - VAR1
       T3 = S - VAR3
       Q(1) = T1 * T2
       Q(2) = T3 * T2
       Q(3) = T3 * T1
       T1 = VAR3 - VAR2
       T2 = VAR3 - VAR1
       T3 = VAR2 - VAR1
       Q(1) =  Q(1)  / (T1 * T2)
       Q(2) = -Q(2)  / (T1 * T3)
       Q(3) =  Q(3)  / (T2 * T3)
!
! End main if
    END IF
!
  End Procedure QXZ117
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure CSpline_Coeff
!
!======================================================================
!  Calculate the coefficients b(i), c(i), and d(i), i=1,2,...,n
!  for cubic spline interpolation
!  s(x) = y(i) + b(i)*(x-x(i)) + c(i)*(x-x(i))**2 + d(i)*(x-x(i))**3
!  for  x(i) <= x <= x(i+1)
!  Alex G: January 2010
!----------------------------------------------------------------------
!  input..
!  x = the arrays of data abscissas (in strictly increasing order)
!  y = the arrays of data ordinates
!  n = size of the arrays xi() and yi() (n>=2)
!  output..
!  b, c, d  = arrays of spline coefficients
!  comments ...
!  spline.f90 program is based on fortran version of program spline.f
!  the accompanying function ispline can be used for interpolation
!======================================================================
!
    Integer(KIND=ikind) :: i, j, gap
    Real(KIND=rkind)    :: h
!
    gap = n - 1_ikind
!
! check input
!
    If      ( n .lt. 2_ikind ) Then
       Write (*,*) 'Less than 2 points, cannot determine Cubic Spline coefficients'
    Else If ( n .lt. 3_ikind ) then
       b(1) = (y(2)-y(1))/(x(2)-x(1))   ! linear interpolation
       c(1) = 0.0_rkind
       d(1) = 0.0_rkind
       b(2) = b(1)
       c(2) = 0.0_rkind
       d(2) = 0.0_rkind
    Else
!
! step 1: preparation
!
       d(1) = x(2) - x(1)
       c(2) = (y(2) - y(1))/d(1)
       Do i = 2, gap
          d(i) = x(i+1) - x(i)
          b(i) = 2.0_rkind*(d(i-1) + d(i))
          c(i+1) = (y(i+1) - y(i))/d(i)
          c(i) = c(i+1) - c(i)
       End Do
!
! step 2: end conditions
!
       b(1) = -d(1)
       b(n) = -d(n-1)
       c(1) = 0.0_rkind
       c(n) = 0.0_rkind
       If ( n .ne. 3 ) Then
          c(1) = c(3)/(x(4)-x(2)) - c(2)/(x(3)-x(1))
          c(n) = c(n-1)/(x(n)-x(n-2)) - c(n-2)/(x(n-1)-x(n-3))
          c(1) = c(1)*d(1)**2/(x(4)-x(1))
          c(n) = -c(n)*d(n-1)**2/(x(n)-x(n-3))
       End If
!
! step 3: forward elimination
!
       Do i = 2, n
          h = d(i-1)/b(i-1)
          b(i) = b(i) - h*d(i-1)
          c(i) = c(i) - h*c(i-1)
       End Do
!
! step 4: back substitution
!
       c(n) = c(n)/b(n)
       Do j = 1, gap
          i = n - j
          c(i) = (c(i) - d(i)*c(i+1))/b(i)
       End Do
!
! step 5: compute spline coefficients
!
       b(n) = (y(n) - y(gap))/d(gap) + d(gap)*(c(gap) + 2.0_rkind*c(n))
       do i = 1, gap
          b(i) = (y(i+1) - y(i))/d(i) - d(i)*(c(i+1) + 2.0_rkind*c(i))
          d(i) = (c(i+1) - c(i))/d(i)
          c(i) = 3.0_rkind*c(i)
       End Do
       c(n) = 3.0_rkind*c(n)
       d(n) = d(n-1)
!
    End If
!
  End Procedure CSpline_Coeff
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_data_smod
