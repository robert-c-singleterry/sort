Module sort_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: Sort_Data
!
!****************************************************************************************************
!
  Type Sort_Data
!
     Private
!
     Integer(KIND=ikind)                            :: QS=1,                              BS=2
     Integer(KIND=ikind)                            :: First_Sort_Method=1, Last_Sort_Method=2
!
     Integer(KIND=ikind)                            :: Method
!
     Integer(KIND=ikind), Allocatable, Dimension(:) :: A_int
     Real   (KIND=rkind), Allocatable, Dimension(:) :: A_real
     Character(LEN=:),    Allocatable, Dimension(:) :: A_char
!
  Contains
!
     Procedure, Public  :: set_Method
!
     Procedure, Public  :: get_Quick_Sort
     Procedure, Public  :: get_Binary_Sort
!
     Procedure, Private ::                sort_data_int,   sort_data_real,  sort_data_char
     Generic,   Public  :: sort_data   => sort_data_int,   sort_data_real,  sort_data_char
!
     Procedure, Private ::                Quick_Sort_Int,  Quick_Sort_Real,  Quick_Sort_Char
     Generic,   Private :: Quick_Sort  => Quick_Sort_Int,  Quick_Sort_Real,  Quick_Sort_Char
!
     Procedure, Private ::                Binary_Sort_Int, Binary_Sort_Real, Binary_Sort_Char
     Generic,   Private :: Binary_Sort => Binary_Sort_Int, Binary_Sort_Real, Binary_Sort_Char
!
     Procedure, Private ::                Partition_Int,   Partition_Real,   Partition_Char
     Generic,   Private :: Partition   => Partition_Int,   Partition_Real,   Partition_Char
!
  End Type Sort_Data
!
!****************************************************************************************************
!
  Interface
!
!****************************************************************************************************
! Public: set the sorting method
!****************************************************************************************************
!
     Module Function set_Method ( this, method ) Result ( Success )
       Implicit None
       Class ( Sort_Data ), Intent(inout) :: this
       Integer(KIND=ikind), Intent(in)    :: method
       Logical                            :: Success
     End Function set_Method
!
!****************************************************************************************************
! Public: get the quick sort key
!****************************************************************************************************
!
     Module Function get_Quick_Sort ( this ) Result ( ans )
       Implicit None
       Class ( Sort_Data ), Intent(inout) :: this
       Integer(KIND=ikind)                :: ans
     End Function get_Quick_Sort
!
!****************************************************************************************************
! Public: get the binary sort key
!****************************************************************************************************
!
     Module Function get_Binary_Sort ( this ) Result ( ans )
       Implicit None
       Class ( Sort_Data ), Intent(inout) :: this
       Integer(KIND=ikind)                :: ans
     End Function get_Binary_Sort
!
!****************************************************************************************************
! Public: sort the data (Integer, Real, Character)
!****************************************************************************************************
!
     Module Function sort_data_int ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                            Intent(inout) :: this
       Integer(KIND=ikind),              Dimension(:), Intent(in)    :: array_in
       Logical, Optional,                              Intent(in)    :: High_to_Low
       Integer(KIND=ikind), Allocatable, Dimension(:)                :: array_out
     End Function sort_data_int
!
     Module Function sort_data_real ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                         Intent(inout) :: this
       Real(KIND=rkind),              Dimension(:), Intent(in)    :: array_in
       Logical, Optional,                           Intent(in)    :: High_to_Low
       Real(KIND=rkind), Allocatable, Dimension(:)                :: array_out
     End Function sort_data_real
!
     Module Function sort_data_char ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                         Intent(inout) :: this
       Character(LEN=*),              Dimension(:), Intent(in)    :: array_in
       Logical, Optional,                           Intent(in)    :: High_to_Low
       Character(LEN=:), Allocatable, Dimension(:)                :: array_out
     End Function sort_data_char
!
!****************************************************************************************************
! Private: Quick Sort Algorithm
!****************************************************************************************************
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
!****************************************************************************************************
! Private: Binary Sort Algorithm
!****************************************************************************************************
!
     Module Subroutine Binary_Sort_Int ( this, A )
       Implicit None
       Class ( Sort_Data ),               Intent(inout) :: this
       Integer(KIND=ikind), Dimension(:), Intent(inout) :: A
     End Subroutine Binary_Sort_Int
!
     Module Subroutine Binary_Sort_Real ( this, A )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Real(KIND=rkind), Dimension(:), Intent(inout) :: A
     End Subroutine Binary_Sort_Real
!
     Module Subroutine Binary_Sort_Char ( this, A )
       Implicit None
       Class ( Sort_Data ),            Intent(inout) :: this
       Character(LEN=*), Dimension(:), Intent(inout) :: A
     End Subroutine Binary_Sort_Char
!
!****************************************************************************************************
! Private: Partition for the Quick Sort Algorithm
!****************************************************************************************************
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
!****************************************************************************************************
!
  End Interface
!
End Module sort_data_mod
