Submodule ( sort_data_mod ) quick_sort_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Int
     Integer(KIND=ikind) :: pivot
     If ( Size(A) .le. 1 ) Then
        B = A
     Else
        pivot = A ( Size(A) / 2 + 1 )
        B = [ this%Quick_Sort ( pack ( A, A .lt. pivot ) ), pack ( A, A .eq. pivot ), this%Quick_Sort ( pack ( A, A .gt. pivot ) ) ]
     End If
  End Procedure Quick_Sort_Int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Real
     Real(KIND=rkind) :: pivot
     If ( Size(A) .le. 1 ) Then
        B = A
     Else
        pivot = A ( Size(A) / 2 + 1 )
        B = [ this%Quick_Sort ( pack ( A, A .lt. pivot ) ), pack ( A, A .eq. pivot ), this%Quick_Sort ( pack ( A, A .gt. pivot ) ) ]
     End If
  End Procedure Quick_Sort_Real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Char
     Character(len=len(A)) :: pivot
     If ( Size(A) .le. 1 ) Then
        B = A
     Else
        pivot = A ( Size(A) / 2 + 1 )
        B = [ this%Quick_Sort ( pack ( A, A .lt. pivot ) ), pack ( A, A .eq. pivot ), this%Quick_Sort ( pack ( A, A .gt. pivot ) ) ]
     End If
  End Procedure Quick_Sort_Char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule quick_sort_smod
