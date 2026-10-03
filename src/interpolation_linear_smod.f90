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
     Integer(KIND=ikind) :: i, top, bot
     Real(KIND=rkind)    :: t
!
     If ( X0 .lt. this%X(1)            ) Error Stop "XO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( X0 .gt. this%X(Size(this%X)) ) Error Stop "XO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     Do i = 2, Size(this%X)
        If ( X0 .lt. this%X(i) ) Then
           top = i
           bot = i - 1_ikind
           Exit
        End If
     End Do
!
     t = ( X0 - this%X(bot) ) / ( this%X(top) - this%X(bot) )
!
     F0 = (1.0_rkind-t)*this%F1(bot) + &
                     t *this%F1(top)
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
     If ( X0 .lt. this%X(1)            ) Error Stop "XO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( X0 .gt. this%X(Size(this%X)) ) Error Stop "XO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     If ( Y0 .lt. this%Y(1)            ) Error Stop "YO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( Y0 .gt. this%Y(Size(this%Y)) ) Error Stop "YO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     Do i = 2, Size(this%X)
        If ( X0 .lt. this%X(i) ) Then
           x_top = i
           x_bot = i - 1_ikind
           Exit
        End If
     End Do
!
     Do i = 2, Size(this%Y)
        If ( Y0 .lt. this%Y(i) ) Then
           y_top = i
           y_bot = i - 1_ikind
           Exit
        End If
     End Do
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
     If ( X0 .lt. this%X(1)            ) Error Stop "XO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( X0 .gt. this%X(Size(this%X)) ) Error Stop "XO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     If ( Y0 .lt. this%Y(1)            ) Error Stop "YO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( Y0 .gt. this%Y(Size(this%Y)) ) Error Stop "YO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     If ( Z0 .lt. this%Z(1)            ) Error Stop "ZO is less than the smallest data point. This Algorithm does not perform extrapolation."
     If ( Z0 .gt. this%Z(Size(this%Z)) ) Error Stop "ZO is greater than the largest data point. This Algorithm does not perform extrapolation."
!
     Do i = 2, Size(this%X)
        If ( X0 .lt. this%X(i) ) Then
           x_top = i
           x_bot = i - 1_ikind
           Exit
        End If
     End Do
!
     Do i = 2, Size(this%Y)
        If ( Y0 .lt. this%Y(i) ) Then
           y_top = i
           y_bot = i - 1_ikind
           Exit
        End If
     End Do
!
     Do i = 2, Size(this%Z)
        If ( Z0 .lt. this%Z(i) ) Then
           z_top = i
           z_bot = i - 1_ikind
           Exit
        End If
     End Do
!
     t = ( X0 - this%X(x_bot) ) / ( this%X(x_top) - this%X(x_bot) )
     u = ( Y0 - this%Y(y_bot) ) / ( this%Y(y_top) - this%Y(y_bot) )
     v = ( Z0 - this%Z(y_bot) ) / ( this%Z(y_top) - this%Z(y_bot) )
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
