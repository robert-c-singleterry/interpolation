Submodule ( interpolation_data_mod ) interpolation_aitken_neville_smod
!
  Implicit None
!
Contains
!
!****************************************************************************************************
! Algorithm created by Google AI
!****************************************************************************************************
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Aitken_Neville_1D
!
     F0 = AN_1D ( this%X, this%F1, X0 )
!
  End    Procedure Aitken_Neville_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Aitken_Neville_2D
!
     Integer(KIND=ikind)                         :: i, j, nx, ny
     Real(KIND=rkind), Allocatable, Dimension(:) :: yt, X, F
!
     nx = this%N2(1)
     ny = this%N2(2)
!
     Allocate ( yt(ny) )
!
     Do j = 1, ny
        Allocate ( X(nx), source=this%X )
        Allocate ( F(nx) )
        Do i = 1, nx
           F(i) = this%F2(i,j)
        End Do
        yt(j) = AN_1D ( X, F, X0 )
        Deallocate ( X, F )
     End Do
!
     F0 = AN_1D ( this%Y, yt, Y0 )
!
     Deallocate ( yt )
!
  End    Procedure Aitken_Neville_2D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Aitken_Neville_3D
!
     Integer(KIND=ikind)                           :: i, j, k, nx, ny, nz
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: yt
     Real(KIND=rkind), Allocatable, Dimension(:  ) :: zt, X, F
!
     nx = this%N3(1)
     ny = this%N3(2)
     nz = this%N3(3)
!
     Allocate ( yt(ny,nz) )
     Do j = 1, nz
        Do i = 1, ny
           Allocate ( X(nx) )
           Allocate ( F(nx) )
           Do k = 1, nx
              X(k) = this%X(k)
              F(k) = this%F3(k,i,j)
           End Do
           yt(i,j) = AN_1D ( X, F, X0 )
           Deallocate ( X, F )
        End Do
     End Do
!
     Allocate ( zt(nz) )
     Do j = 1, nz
        zt(j) = AN_1D ( this%Y, yt(:,j), Y0 )
     End Do
!
     F0 = AN_1D ( this%Z, zt, Z0 )
!
     Deallocate ( yt, zt )
!
  End    Procedure Aitken_Neville_3D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Function AN_1D ( X, F, X0 ) Result ( F0 )
!
    Implicit None
!
    Real(KIND=rkind), Dimension(:), Intent(in)  :: X, F
    Real(KIND=rkind),               Intent(in)  :: X0
    Real(KIND=rkind)                            :: F0
!
    Integer(KIND=ikind)                         :: i, j, n
    Real(KIND=rkind), Allocatable, Dimension(:) :: p
!
    If ( Size(X) .eq. Size(F) ) Then
!
       n = Size(X)
       Allocate ( p(n) )
       p = F
!
       Do j = 1, n-1
          Do i = 1, n-j
             p(i) = ( (X0-X(i+j))*p(i) + (X(i)-X0)*p(i+1) ) / (X(i)-X(i+j))
          End Do
       End Do
!
       F0 = p(1)
!
       Deallocate ( p )
!
    Else
!
       Error Stop "AN_1D: The size of X and the size of F are not the same"
!
    End If
!
  End Function AN_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_aitken_neville_smod
