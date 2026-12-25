Submodule ( sort_data_mod ) binary_sort_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Int
     Integer(KIND=ikind) :: n, mid
     n = Size(A)
     If ( n .le. 1 ) Then
        B = A
     Else
        mid = n / 2
        B = merge_sorted_int ( this%Binary_Sort ( A(1:mid) ), this%Binary_Sort ( A(mid+1:n) ) )
     End If
  End    Procedure Binary_Sort_Int
!
  Pure Function merge_sorted_int ( left, right ) Result ( merged )
    Integer(KIND=ikind),              Dimension(:), Intent(in) :: left, right
    Integer(KIND=ikind), Allocatable, Dimension(:)             :: merged
    Integer(KIND=ikind)                                        :: i, j, k, n_left, n_right
!
    n_left = size(left)
    n_right = size(right)
    Allocate ( merged ( n_left + n_right ) )
!
    i = 1
    j = 1
    k = 1
!
    Do While ( ( i .le. n_left )  .and.  ( j .le. n_right ) )
       If ( left(i) .le. right(j) ) Then
          merged(k) = left(i)
          i = i + 1
       Else
          merged(k) = right(j)
          j = j + 1
       End If
       k = k + 1
    End Do
!
    If ( i .le. n_left  ) merged(k:) = left (i:n_left )
    If ( j .le. n_right ) merged(k:) = right(j:n_right) 
!
  End Function merge_sorted_int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Real
     Integer(KIND=ikind) :: n, mid
     n = Size(A)
     If ( n .le. 1 ) Then
        B = A
     Else
        mid = n / 2
        B = merge_sorted_real ( this%Binary_Sort ( A(1:mid) ), this%Binary_Sort ( A(mid+1:n) ) )
     End If
  End    Procedure Binary_Sort_Real
!
  Pure Function merge_sorted_real ( left, right ) Result ( merged )
    Real(KIND=rkind),              Dimension(:), Intent(in) :: left, right
    Real(KIND=rkind), Allocatable, Dimension(:)             :: merged
    Integer(KIND=ikind)                                     :: i, j, k, n_left, n_right
!
    n_left = size(left)
    n_right = size(right)
    Allocate ( merged ( n_left + n_right ) )
!
    i = 1
    j = 1
    k = 1
!
    Do While ( ( i .le. n_left )  .and.  ( j .le. n_right ) )
       If ( left(i) .le. right(j) ) Then
          merged(k) = left(i)
          i = i + 1
       Else
          merged(k) = right(j)
          j = j + 1
       End If
       k = k + 1
    End Do
!
    If ( i .le. n_left  ) merged(k:) = left (i:n_left )
    If ( j .le. n_right ) merged(k:) = right(j:n_right)
!
  End Function merge_sorted_real
  !
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Binary_Sort_Char
     Integer(KIND=ikind) :: n, mid
     n = Size(A)
     If ( n .le. 1 ) Then
        B = A
     Else
        mid = n / 2
        B = merge_sorted_char ( this%Binary_Sort ( A(1:mid) ), this%Binary_Sort ( A(mid+1:n) ) )
     End If
  End    Procedure Binary_Sort_Char
!
  Pure Function merge_sorted_char ( left, right ) Result ( merged )
    Character(LEN=*),                                      Dimension(:), Intent(in) :: left, right
    Character(LEN=max(len(left),len(right))), Allocatable, Dimension(:)             :: merged
    Integer(KIND=ikind)                                                             :: i, j, k, n_left, n_right
!
    n_left = size(left)
    n_right = size(right)
    Allocate ( merged ( n_left + n_right ) )
!
    i = 1
    j = 1
    k = 1
!
    Do While ( ( i .le. n_left )  .and.  ( j .le. n_right ) )
       If ( left(i) .le. right(j) ) Then
          merged(k) = left(i)
          i = i + 1
       Else
          merged(k) = right(j)
          j = j + 1
       End If
       k = k + 1
    End Do
!
    If ( i .le. n_left  ) merged(k:) = left (i:n_left )
    If ( j .le. n_right ) merged(k:) = right(j:n_right)
!
  End Function merge_sorted_char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule binary_sort_smod
