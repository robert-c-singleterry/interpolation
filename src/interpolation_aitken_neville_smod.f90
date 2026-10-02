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
     Integer(KIND=ikind)                         :: j, ny
     Real(KIND=rkind), Allocatable, Dimension(:) :: yt
!
     ny = this%N2(2)
!
     Allocate ( yt(ny) )
     Do j = 1, ny
        yt(j) = AN_1D ( this%X, this%F2(:,j), X0 )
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
     Integer(KIND=ikind)                           :: i, j, ny, nz
     Real(KIND=rkind), Allocatable, Dimension(:,:) :: yt
     Real(KIND=rkind), Allocatable, Dimension(:  ) :: zt
!
     ny = this%N3(2)
     nz = this%N3(3)
!
     Allocate ( yt(ny,nz) )
     Allocate ( zt(nz) ) 
    Do j = 1, nz
        Do i = 1, ny
           yt(i,j) = AN_1D ( this%X, this%F3(:,i,j), X0 )
        End Do
     End Do
!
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
  Pure Function AN_1D ( X, F, X0 ) Result ( ans )
!
    Implicit None
!
    Real(KIND=rkind), Dimension(:),  Intent(in) :: X, F
    Real(KIND=rkind),                Intent(in) :: X0
    Real(KIND=rkind)                            :: ans
!
    Integer(KIND=ikind)                         :: i, j, n
    Real(KIND=rkind), Allocatable, Dimension(:) :: p
!
    n = Size(X)
    p = F
!
    Do j = 1, n-1
       Do i = 1, n-j
          p(i) = ( (X0-X(i+j))*p(i) + (X(i)-X0)*p(i+1) ) / (X(i)-X(i+j))
       End Do
    End Do
!
    ans = p(1)
!
    Deallocate ( p )
!
  End Function AN_1D
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_aitken_neville_smod
