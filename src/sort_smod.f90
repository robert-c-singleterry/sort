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
  Module Procedure set_Method
     If ( method .lt. this%First_Sort_Method  .or.  method .gt. this%Last_Sort_Method ) Then
        Success = .false.
     Else
        this%Method = method
        Success = .true.
     End If
  End    Procedure set_Method
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Quick_Sort
     ans = this%QS
  End    Procedure get_Quick_Sort
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure get_Binary_Sort
     ans = this%BS
  End    Procedure get_Binary_Sort
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_char
     Integer(KIND=ikind)          :: i, n
     Character(LEN=len(array_in(1))) :: temp
     n = Size(array_in)
     Allocate ( Character(LEN=len(array_in(1))) :: this%A_char(n) )
     this%A_char = array_in
     If ( this%Method .eq. this%QS ) Then
        Call this%Quick_Sort ( this%A_char )
     Else
        Call this%Binary_Sort ( this%A_char )
     End If
     array_out = this%A_char
     Deallocate ( this%A_char )
     If ( Present(High_to_Low) ) Then
        Do i = 1, n/2
           temp             = array_out(i)
           array_out(i)     = array_out(n-i+1)
           array_out(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_real
     Integer(KIND=ikind) :: i, n
     Real(KIND=rkind)    :: temp
     n = Size(array_in)
     Allocate ( this%A_real(n), source=array_in )
     If ( this%Method .eq. this%QS ) Then
        Call this%Quick_Sort ( this%A_real )
     Else
        Call this%Binary_Sort ( this%A_real )
     End If
     Allocate ( array_out(n), source=this%A_real )
     Deallocate ( this%A_real )
     If ( Present(High_to_Low) ) Then
        Do i = 1, n/2
           temp             = array_out(i)
           array_out(i)     = array_out(n-i+1)
           array_out(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_int
     Integer(KIND=ikind) :: i, n
     Integer(KIND=ikind) :: temp
     n = Size(array_in)
     Allocate ( this%A_int(n), source=array_in )
     If ( this%Method .eq. this%QS ) Then
        Call this%Quick_Sort ( this%A_int )
     Else
        Call this%Binary_Sort ( this%A_int )
     End If
     Allocate ( array_out(n), source=this%A_int )
     Deallocate ( this%A_int )
     If ( Present(High_to_Low) ) Then
        Do i = 1, n/2
           temp             = array_out(i)
           array_out(i)     = array_out(n-i+1)
           array_out(n-i+1) = temp
        End Do
     End If
  End Procedure sort_data_int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule sort_smod
