Submodule ( sort_data_mod ) sort_data_smod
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
!
     Integer(KIND=ikind)                                        :: i, n
     Character(LEN=len(array_in(1)))                            :: temp
     Character(LEN=len(array_in(1))), Allocatable, Dimension(:) :: A
     Logical                                                    :: swap
!
     If ( Present(High_to_Low) ) Then
        swap = High_to_Low
     Else
        swap = .false.
     End If
!
     A = array_in
!
     If      ( this%Method .eq. this%QS ) Then
        A = this%Quick_Sort  ( A )
     Else If ( this%Method .eq. this%BS ) Then
        A = this%Binary_Sort ( A )
     Else
        Error Stop "sort_data_char: Incorrect method value"
     End If
!
     If ( swap ) Then
        array_out = A(ubound(A,1):lbound(A,1):-1)
     Else
        array_out = A
     End If
!
     Deallocate ( A )
!
  End Procedure sort_data_char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_real
!
     Integer(KIND=ikind)                         :: i, n
     Real(KIND=rkind)                            :: temp
     Real(KIND=rkind), Allocatable, Dimension(:) :: A
     Logical                                                    :: swap
!
     If ( Present(High_to_Low) ) Then
        swap = High_to_Low
     Else
        swap = .false.
     End If
!
     A = array_in
!
     If      ( this%Method .eq. this%QS ) Then
        A = this%Quick_Sort  ( A )
     Else If ( this%Method .eq. this%BS ) Then
        A = this%Binary_Sort ( A )
     Else
        Error Stop "sort_data_real: Incorrect method value"
     End If
!
     If ( swap ) Then
        array_out = A(ubound(A,1):lbound(A,1):-1)
     Else
        array_out = A
     End If
!
     Deallocate ( A )
!
  End Procedure sort_data_real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure sort_data_int
!
     Integer(KIND=ikind)                            :: i, n
     Integer(KIND=ikind)                            :: temp
     Integer(KIND=ikind), Allocatable, Dimension(:) :: A
     Logical                                                    :: swap
!
     If ( Present(High_to_Low) ) Then
        swap = High_to_Low
     Else
        swap = .false.
     End If
!
     A = array_in
!
     If      ( this%Method .eq. this%QS ) Then
        A = this%Quick_Sort  ( A )
     Else If ( this%Method .eq. this%BS ) Then
        A = this%Binary_Sort ( A )
     Else
        Error Stop "sort_data_int: Incorrect method value"
     End If
!
     If ( swap ) Then
        array_out = A(ubound(A,1):lbound(A,1):-1)
     Else
        array_out = A
     End If
!
     Deallocate ( A )
!
  End Procedure sort_data_int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule sort_data_smod
