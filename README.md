# Description

This project sorts character (case senitive), real, integer arrays in place.  The algorithm is the quick sort algorithm.  The default is to sort low to high.  An optional flag can sort the array from high to low.

There is an issue with fortran strings (or maybe just an Intel issue?).  If the character string has a `_` in it, then they will not be sorted properly.  When I use this project, I replace `_`'s with `!`'s.

# Objects Created

Objects created
- Sort_Data

Public functions
- none

Public subroutines:
- Sort_Data ( C, High_to_Low= )
   * C           - Char(LEN=*), dimen(:): the array to sort in place
   * High_to_Low - logical, Optional: a flag to sort the resultant array from high to low or low to high (default is low to high)
- Sort_Data ( R, High_to_Low= )
   * R           - rkind, dimen(:): the array to sort in place
   * High_to_Low - logical, Optional: a flag to sort the resultant array from high to low or low to high (default is low to high)
- Sort_Data ( I, High_to_Low= )
   * I           - ikind, dimen(:): the array to sort in place
   * High_to_Low - logical, Optional: a flag to sort the resultant array from high to low or low to high (default is low to high)

Public data:
- none

# Use

```fortran
Use kind_parameters_mod
Use sort_data_mod
!
Character(LEN=1), Dimension(3) :: Array = [ 'a', 'B', c' ]
Type ( Sort_Data )             :: SD
!
Call SD%Sort_Data ( Array )
Call SD%Sort_Data ( Array, .true. )
```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing is needed.

# Left to do

- nothing

