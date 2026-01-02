Module sort_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: Sort_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Type Sort_Data
!
     Private
     Integer(KIND=ikind), Private, Allocatable, Dimension(:) :: A_int
     Real   (KIND=rkind), Private, Allocatable, Dimension(:) :: A_real
     Character(LEN=:),    Private, Allocatable, Dimension(:) :: A_char
!
  Contains
!
     Procedure, Private ::               Partition_Int,  Partition_Real,  Partition_Char
     Generic,   Private :: Partition  => Partition_Int,  Partition_Real,  Partition_Char
!
     Procedure, Private ::               Quick_Sort_Int, Quick_Sort_Real, Quick_Sort_Char
     Generic,   Private :: Quick_Sort => Quick_Sort_Int, Quick_Sort_Real, Quick_Sort_Char
!
     Procedure, Private ::               sort_data_int,  sort_data_real,  sort_data_char
     Generic,   Public  :: sort_data  => sort_data_int,  sort_data_real,  sort_data_char
!
  End Type Sort_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine sort_data_int ( this, array, High_to_Low )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Integer(KIND=ikind), Dimension(:), Intent(inout) :: array
       Logical, Optional,                 Intent(in)    :: High_to_Low
     End Subroutine sort_data_int
!
     Module Subroutine sort_data_real ( this, array, High_to_Low )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Real(KIND=rkind),    Dimension(:), Intent(inout) :: array
       Logical, Optional,                 Intent(in)    :: High_to_Low
     End Subroutine sort_data_real
!
     Module Subroutine sort_data_char ( this, array, High_to_Low )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Character(LEN=*),    Dimension(:), Intent(inout) :: array
       Logical, Optional,                 Intent(in)    :: High_to_Low
     End Subroutine sort_data_char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Recursive Subroutine Quick_Sort_Int ( this, A )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Integer(KIND=ikind), Dimension(:), Intent(inout) :: A
     End Subroutine Quick_Sort_Int
!
     Module Recursive Subroutine Quick_Sort_Real ( this, A )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(inout) :: A
     End Subroutine Quick_Sort_Real
!
     Module Recursive Subroutine Quick_Sort_Char ( this, A )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Character(LEN=*), Dimension(:), Intent(inout) :: A
     End Subroutine Quick_Sort_Char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
     Module Subroutine Partition_Int ( this, A, marker )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Integer(KIND=ikind), Dimension(:), Intent(inout) :: A
       Integer(KIND=ikind),               Intent(inout) :: marker
     End Subroutine Partition_Int
!
     Module Subroutine Partition_Real ( this, A, marker )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(inout) :: A
       Integer(KIND=ikind),            Intent(inout) :: marker
     End Subroutine Partition_Real
!
     Module Subroutine Partition_Char ( this, A, marker )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Character(LEN=*), Dimension(:), Intent(inout) :: A
       Integer(KIND=ikind),            Intent(inout) :: marker
     End Subroutine Partition_Char
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module sort_data_mod
