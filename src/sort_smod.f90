Submodule ( sort_data_mod ) sort_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_char
     Integer(KIND=ikind)          :: i, n
     Character(LEN=len(array(1))) :: temp
     Allocate ( this%A_char, source=array )
     Call this%Quick_Sort ( this%A_char )
     array = this%A_char
     Deallocate ( this%A_char )
     If ( Present(High_to_Low) ) Then
        n = Size(array)
        Do i = 1, n/2
           temp         = array(i)
           array(i)     = array(n-i+1)
           array(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_real
     Integer(KIND=ikind) :: i, n
     Real(KIND=rkind)    :: temp
! Change facilitated by ray_test_test and ifx 2024.0
! Original Line:     Allocate ( this%A_real, source=array )
     Allocate ( this%A_real(Size(array)) )
     this%A_real = array
! End of change
     Call this%Quick_Sort ( this%A_real )
     array = this%A_real
     Deallocate ( this%A_real )
     If ( Present(High_to_Low) ) Then
        n = Size(array)
        Do i = 1, n/2
           temp         = array(i)
           array(i)     = array(n-i+1)
           array(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_int
     Integer(KIND=ikind) :: i, n
     Integer(KIND=ikind) :: temp
     Allocate ( this%A_int, source=array )
     Call this%Quick_Sort ( this%A_int )
     array = this%A_int
     Deallocate ( this%A_int )
     If ( Present(High_to_Low) ) Then
        n = Size(array)
        Do i = 1, n/2
           temp         = array(i)
           array(i)     = array(n-i+1)
           array(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule sort_smod
