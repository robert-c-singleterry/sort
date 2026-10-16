Submodule ( sort_data_mod ) binary_sort_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Int
!
     Integer(KIND=ikind) :: i, j, low, high, mid, pos
     Integer(KIND=ikind) :: key
!
! Loop over all but the first 
!
     Do i = 2, Size(A)
!
! Initialize values
!
        key  = A(i)
        low  = 1_ikind
        high = i - 1_ikind
!
! Binary search for the insertion point (the low value is the correct index)
!
        Do While ( low .le. high )
           mid = ( low + high ) / 2_ikind
           If ( key .lt. A(mid) ) Then
              high = mid - 1_ikind
           Else
              low  = mid + 1_ikind
           End If
        End Do
        pos = low
!
! Shift elements to the right to make space
!
        do j = i-1, pos, -1
           A(j+1) = A(j)
        end do
!
! Set value
!
        A(pos) = key
!
! End of loop
!
     End Do
!
  End    Procedure Binary_Sort_Int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Real
!
     Integer(KIND=ikind) :: i, j, low, high, mid, pos
     Real(KIND=rkind)    :: key
!
! Loop over all but the first 
!
     Do i = 2, Size(A)
!
! Initialize values
!
        key  = A(i)
        low  = 1_ikind
        high = i - 1_ikind
!
! Binary search for the insertion point (the low value is the correct index)
!
        Do While ( low .le. high )
           mid = ( low + high ) / 2_ikind
           If ( key .lt. A(mid) ) Then
              high = mid - 1_ikind
           Else
              low  = mid + 1_ikind
           End If
        End Do
        pos = low
!
! Shift elements to the right to make space
!
        do j = i-1, pos, -1
           A(j+1) = A(j)
        end do
!
! Set value
!
        A(pos) = key
!
! End of loop
!
     End Do
!
  End    Procedure Binary_Sort_Real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Char
!
     Integer(KIND=ikind)   :: i, j, low, high, mid, pos
     Character(LEN=len(A)) :: key
!
! Loop over all but the first 
!
     Do i = 2, Size(A)
!
! Initialize values
!
        key  = A(i)
        low  = 1_ikind
        high = i - 1_ikind
!
! Binary search for the insertion point (the low value is the correct index)
!
        Do While ( low .le. high )
           mid = ( low + high ) / 2_ikind
           If ( key .lt. A(mid) ) Then
              high = mid - 1_ikind
           Else
              low  = mid + 1_ikind
           End If
        End Do
        pos = low
!
! Shift elements to the right to make space
!
        do j = i-1, pos, -1
           A(j+1) = A(j)
        end do
!
! Set value
!
        A(pos) = key
!
! End of loop
!
     End Do
!
  End    Procedure Binary_Sort_Char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule binary_sort_smod
