Submodule ( interpolation_data_mod ) interpolation_lagrange_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Set the Lagrange order for 1D data
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_order_1
!
     If ( this%Algo  .and.  this%fun ) Then
!
        If ( ( IORDERX .ne. 1_ikind )  .and.  ( IORDERX .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_1: IORDERX does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        this%IORIN = IORDERX
        this%IOREX = IORDERX
        this%Ord = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_order_1: set_algorithm nor set_function was run'
        Success = .false.
        Return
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
        If ( ( IORDERX .ne. 1_ikind )  .and.  ( IORDERX .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_2: IORDERX does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        If ( ( IORDERY .ne. 1_ikind )  .and.  ( IORDERY .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_2: IORDERY does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        this%IORDER2(1) = IORDERX
        this%IORDER2(2) = IORDERY
        this%Ord = .true.
        Success = .true.
!
     Else
!
        Write ( *, '(a)' ) 'set_order_2: set_algorithm nor set_function was run'
        Success = .false.
        Return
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
        If ( ( IORDERX .ne. 1_ikind )  .and.  ( IORDERX .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_3: IORDERX does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        If ( ( IORDERY .ne. 1_ikind )  .and.  ( IORDERY .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_3: IORDERY does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        If ( ( IORDERZ .ne. 1_ikind )  .and.  ( IORDERZ .ne. 2_ikind ) ) Then
           Write ( *, '(a)' ) 'set_order_3: IORDERZ does not equal 1 or 2'
           Success = .false.
           Return
        End If
!
        this%IORDER3(1) = IORDERX
        this%IORDER3(2) = IORDERY
        this%IORDER3(3) = IORDERZ
        this%Ord = .true.
        Success = .true.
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
!****************************************************************************************************
! Function IUNI uses a 1st or 2nd order Lagrangian interpolation or extrapolation (IORDER)
!     for a monovariate function F(X)
!
! Call ID%set_function ( X, F )
! Call ID%set_order ( IORDER )
! F0 = ID%Interpolate ( X0 )
! Call ID%clear ( )
!
! This is modified version of IUNI from Langley Math Library for Modern Fortran
!****************************************************************************************************
!
  Module Procedure IUNI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Local Variables
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: IOR, IEX, L
     Real(KIND=rkind)    :: FACT, V1, V2, V3, YY1, YY2
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Are there enough points in X to work
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     If ( this%N1-1_ikind .lt. this%IORIN ) Then
        Error Stop "IUNI: not enough grid points to effect interpolation algorithm"
     End If
!
     If ( this%N1-1_ikind .lt. this%IOREX ) Then
        Error Stop "IUNI: not enough grid points to effect extrapolation algorithm"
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
!****************************************************************************************************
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
!****************************************************************************************************
!
  Module Procedure IBI
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Local Variables
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: i, j, LL, LR, KL, KR, KP1, LP1
     Real(KIND=rkind)    ::  SUM, P(3), S(3)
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
     CALL QXZ116 ( X0, this%X, this%IPT2(1), this%N2(1) ) 
     CALL QXZ115 ( this%IPT2(1), this%IORDER2(1), X0, LL, LR, this%X, this%N2(1) )
     CALL QXZ117 ( X0, this%X(LR), this%X(LL+1), this%X(LL), S, this%IORDER2(1) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Y variable      
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL QXZ116 ( Y0, this%Y, this%IPT2(2), this%N2(2) ) 
     CALL QXZ115 ( this%IPT2(2), this%IORDER2(2), Y0, KL, KR, this%Y, this%N2(2) )
     CALL QXZ117 ( Y0, this%Y(KR), this%Y(KL+1), this%Y(KL), P, this%IORDER2(2) )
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
!****************************************************************************************************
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
!****************************************************************************************************
!
  Module Procedure ITRI
! 
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Local Varaibles
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Integer(KIND=ikind) :: LL, LR, KL, KR, ML, MR, MP1, KP1, LP1, JP1, IP1, i, j, k
     Real(KIND=rkind)    :: SUMY, SUMZ, P(3), S(3), R(3)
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
     CALL QXZ116 ( X0, this%X, this%IPT3(1), this%N3(1) ) 
     CALL QXZ115 ( this%IPT3(1), this%IORDER3(1), X0, KL, KR, this%X, this%N3(1) ) 
     CALL QXZ117 ( X0, this%X(KR),this%X(KL+1), this%X(KL), S, this%IORDER3(1) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Y variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL QXZ116 ( Y0, this%Y, this%IPT3(2), this%N3(2) ) 
     CALL QXZ115 ( this%IPT3(2), this%IORDER3(2), Y0, LL, LR, this%Y, this%N3(2) ) 
     CALL QXZ117 ( Y0, this%Y(LR), this%Y(LL+1), this%Y(LL), P, this%IORDER3(2) )
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Search algorithm and coefficients for Z variable
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     CALL QXZ116 ( Z0, this%Z, this%IPT3(3), this%N3(3) ) 
     CALL QXZ115 ( this%IPT3(3), this%IORDER3(3), Z0, ML, MR, this%Z, this%N3(3) ) 
     CALL QXZ117 ( Z0, this%Z(MR), this%Z(ML+1), this%Z(ML), R, this%IORDER3(3) ) 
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
!
  SUBROUTINE QXZ115(IPT,IORDER,S,IL,IR,VAR,N)
    Implicit None
    Integer(KIND=ikind), Intent(inout) :: IPT
    Integer(KIND=ikind), Intent(in)    :: IORDER, N
    Integer(KIND=ikind), Intent(out)   :: IL, IR
    Real(KIND=rkind),    Intent(in)    :: S, VAR(N) 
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
  END SUBROUTINE QXZ115
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  SUBROUTINE QXZ116(S,VAR,IPOS,NBND)
    Implicit None
    Integer(KIND=ikind), Intent(in)    :: NBND
    Integer(KIND=ikind), Intent(inout) :: IPOS
    Real(KIND=rkind),    Intent(in)    :: S, VAR(NBND)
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
  End SUBROUTINE QXZ116
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  SUBROUTINE QXZ117(S,VAR1,VAR2,VAR3,Q,IORDER)
    Implicit None
    Integer(KIND=ikind), Intent(in)  :: IORDER
    Real(KIND=rkind),    Intent(in)  :: S, VAR1, VAR2, VAR3
    Real(KIND=rkind),    Intent(out) :: Q(3)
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
  End SUBROUTINE QXZ117
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_lagrange_smod
