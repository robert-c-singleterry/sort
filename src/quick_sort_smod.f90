Submodule ( sort_data_mod ) quick_sort_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Int
    Integer(KIND=ikind)                              :: iq
    If ( Size(A) > 1 ) Then
       Call this%Partition  ( A, iq )
       Call this%Quick_Sort ( A(:iq-1) )
       Call this%Quick_Sort ( A(iq:) )
    End If
  End Procedure Quick_Sort_Int
!
  Module Procedure Partition_Int
    Integer(KIND=ikind) :: i, j
    Integer(KIND=ikind) :: temp, x
    x = A(1)
    i = 0
    j = Size(A) + 1
    Do
       j = j-1
       Do
          If ( A(j) <= x ) Exit
          j = j-1
       End Do
       i = i+1
       Do
          If ( A(i) >= x ) Exit
          i = i+1
       End Do
       If ( i < j ) then
          temp = A(i)
          A(i) = A(j)
          A(j) = temp
       Else If ( i == j ) Then
          marker = i+1
          Return
       Else
          marker = i
          Return
       End If
    End Do
  End Procedure Partition_Int
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Real
    Integer(KIND=ikind) :: iq
    If ( Size(A) > 1 ) Then
       Call this%Partition  ( A, iq )
       Call this%Quick_Sort ( A(:iq-1) )
       Call this%Quick_Sort ( A(iq:) )
    End If
  End Procedure Quick_Sort_Real
!
  Module Procedure Partition_Real
    Integer(KIND=ikind) :: i, j
    Real   (KIND=rkind) :: temp, x
    x = A(1)
    i = 0
    j = Size(A) + 1
    Do
       j = j-1
       Do
          If ( A(j) <= x ) Exit
          j = j-1
       End Do
       i = i+1
       Do
          If ( A(i) >= x ) Exit
          i = i+1
       End Do
       If ( i < j ) then
          temp = A(i)
          A(i) = A(j)
          A(j) = temp
       Else If ( i == j ) Then
          marker = i+1
          Return
       Else
          marker = i
          Return
       End If
    End Do
  End Procedure Partition_Real
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Quick_Sort_Char
    Integer(KIND=ikind) :: iq
    If ( Size(A) > 1 ) Then
       Call this%Partition  ( A, iq )
       Call this%Quick_Sort ( A(:iq-1) )
       Call this%Quick_Sort ( A(iq:) )
    End If
  End Procedure Quick_Sort_Char
!
  Module Procedure Partition_Char
    Integer(KIND=ikind)   :: i, j
    Character(LEN=LEN(A)) :: temp, x
    x = A(1)
    i = 0
    j = Size(A) + 1
    Do
       j = j-1
       Do
          If ( A(j) <= x ) Exit
          j = j-1
       End Do
       i = i+1
       Do
          If ( A(i) >= x ) Exit
          i = i+1
       End Do
       If ( i < j ) then
          temp = A(i)
          A(i) = A(j)
          A(j) = temp
       Else If ( i == j ) Then
          marker = i+1
          Return
       Else
          marker = i
          Return
       End If
    End Do
  End Procedure Partition_Char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule quick_sort_smod
