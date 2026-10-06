Submodule ( interpolation_data_mod ) interpolation_linear_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Linear
!
     Integer(KIND=ikind) :: i, x_top, x_bot
     Real(KIND=rkind)    :: t
!
     If ( X0 .lt. this%X(1) ) Then
        x_top = 2_ikind
        x_bot = 1_ikind
     Else If ( X0 .gt. this%X(this%N1) ) Then
        x_top = this%N1
        x_bot = this%N1 - 1_ikind
     Else
        Do i = 2, this%N1
           If ( X0 .le. this%X(i) ) Then
              x_top = i
              x_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     t = ( X0 - this%X(x_bot) ) / ( this%X(x_top) - this%X(x_bot) )
!
     F0 = (1.0_rkind-t)*this%F1(x_bot) + &
                     t *this%F1(x_top)
!
  End    Procedure Linear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure BiLinear
!
     Integer(KIND=ikind) :: i, x_top, x_bot, y_top, y_bot
     Real(KIND=rkind)    :: t, u
!
     If ( X0 .lt. this%X(1) ) Then
        x_top = 2_ikind
        x_bot = 1_ikind
     Else If ( X0 .gt. this%X(this%N2(1)) ) Then
        x_top = this%N2(1)
        x_bot = this%N2(1) - 1_ikind
     Else
        Do i = 2, this%N2(1)
           If ( X0 .le. this%X(i) ) Then
              x_top = i
              x_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     If ( Y0 .lt. this%Y(1) ) Then
        y_top = 2_ikind
        y_bot = 1_ikind
     Else If ( Y0 .gt. this%Y(this%N2(2)) ) Then
        y_top = this%N2(2)
        y_bot = this%N2(2) - 1_ikind
     Else
        Do i = 2, this%N2(2)
           If ( Y0 .le. this%Y(i) ) Then
              y_top = i
              y_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     t = ( X0 - this%X(x_bot) ) / ( this%X(x_top) - this%X(x_bot) )
     u = ( Y0 - this%Y(y_bot) ) / ( this%Y(y_top) - this%Y(y_bot) )
!
     F0 = (1.0_rkind-t)*(1.0_rkind-u)*this%F2(x_bot,y_bot) + &
                     t *(1.0_rkind-u)*this%F2(x_top,y_bot) + &
          (1.0_rkind-t)*           u *this%F2(x_bot,y_top) + &
                     t *           u *this%F2(x_top,y_top)
!
  End    Procedure BiLinear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure TriLinear
!
     Integer(KIND=ikind) :: i, x_top, x_bot, y_top, y_bot, z_top, z_bot
     Real(KIND=rkind)    :: t, u, v
!
     If ( X0 .lt. this%X(1) ) Then
        x_top = 2_ikind
        x_bot = 1_ikind
     Else If ( X0 .gt. this%X(this%N3(1)) ) Then
        x_top = this%N3(1)
        x_bot = this%N3(1) - 1_ikind
     Else
        Do i = 2, this%N3(1)
           If ( X0 .le. this%X(i) ) Then
              x_top = i
              x_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     If ( Y0 .lt. this%Y(1) ) Then
        y_top = 2_ikind
        y_bot = 1_ikind
     Else If ( Y0 .gt. this%X(this%N3(2)) ) Then
        y_top = this%N3(2)
        y_bot = this%N3(2) - 1_ikind
     Else
        Do i = 2, this%N3(2)
           If ( Y0 .le. this%Y(i) ) Then
              y_top = i
              y_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     If ( Z0 .lt. this%Z(1) ) Then
        z_top = 2_ikind
        z_bot = 1_ikind
     Else If ( Z0 .gt. this%X(this%N3(3)) ) Then
        z_top = this%N3(3)
        z_bot = this%N3(3) - 1_ikind
     Else
        Do i = 2, this%N3(3)
           If ( Z0 .le. this%Z(i) ) Then
              z_top = i
              z_bot = i - 1_ikind
              Exit
           End If
        End Do
     End If
!
     t = ( X0 - this%X(x_bot) ) / ( this%X(x_top) - this%X(x_bot) )
     u = ( Y0 - this%Y(y_bot) ) / ( this%Y(y_top) - this%Y(y_bot) )
     v = ( Z0 - this%Z(z_bot) ) / ( this%Z(z_top) - this%Z(z_bot) )
!
     F0 = (1.0_rkind-t)*(1.0_rkind-u)*(1.0_rkind-v)*this%F3(x_bot,y_bot,z_bot) + &
                     t *(1.0_rkind-u)*(1.0_rkind-v)*this%F3(x_top,y_bot,z_bot) + &
          (1.0_rkind-t)*           u *(1.0_rkind-v)*this%F3(x_bot,y_top,z_bot) + &
          (1.0_rkind-t)*(1.0_rkind-u)*           v *this%F3(x_bot,y_bot,z_top) + &
                     t *(1.0_rkind-u)*           v *this%F3(x_top,y_bot,z_top) + &
          (1.0_rkind-t)*           u *           v *this%F3(x_bot,y_top,z_top) + &
                     t *           u *(1.0_rkind-v)*this%F3(x_top,y_top,z_bot) + &
                     t *           u *           v *this%F3(x_top,y_top,z_top)
!
  End    Procedure TriLinear
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule interpolation_linear_smod
