# Description

This project sorts character (case senitive), real, integer arrays in place.  The algorithms are the quick sort algorithm and the binary merge sort algorithm.  The default is to sort low to high.  An optional flag can sort the array from high to low.  All Functions are pure.

There is an issue with fortran strings (or maybe just an Intel issue?).  If the character string has a `_` in it, then they will not be sorted properly.  When I use this project, I replace `_`'s with `!`'s, sort, and then replace `!` to `_`.

# Objects Created

Objects created
- Sort_Data

Public Functions:
- set_Method ( method )
   * method - ikind: the method
   * Result - logical: .true. if sucessful and .false. if failed

Public pure functions
- Sort_Data ( C, High_to_Low= )
   * C           - Char(LEN=*),dimen(:): the array to sort
   * High_to_Low - log,optional: a flag to sort the resultant array from high to low or low to high (default is low to high)
   * Result      - Char(LEN=*),dimen(:): the sorted array
- Sort_Data ( R, High_to_Low= )
   * R           - rkind,dimen(:): the array to sort
   * High_to_Low - log,optional: a flag to sort the resultant array from high to low or low to high (default is low to high)
   * Result      - rkind,dimen(:): the sorted array
- Sort_Data ( I, High_to_Low= )
   * I           - ikind,dimen(:): the array to sort
   * High_to_Low - log,optional: a flag to sort the resultant array from high to low or low to high (default is low to high)
   * Result      - ikind,dimen(:): the sorted array

Public subroutines:
- none

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use sort_data_mod
!
Character(LEN=1), Dimension(3) :: Array_out, Array_in = [ 'd', 'B', 'c' ]
Type ( Sort_Data )             :: SD
!
If      ( SD%set_Method ( SD%get_Quick_Sort()  ) ) Then
   Array_out = SD%Sort_Data ( Array_in         )
   Array_out = SD%Sort_Data ( Array_in, .true. )
Else If ( SD%set_Method ( SD%get_Binary_Sort() ) ) Then
   Array_out = SD%Sort_Data ( Array_in         )
   Array_out = SD%Sort_Data ( Array_in, .true. )
End If
```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing is needed.

# Left to do

1. Add more sort methods
2. make available to gfortran coarrays (OpenMP)
3. make available to ifx coarrays (OpemMPI)
