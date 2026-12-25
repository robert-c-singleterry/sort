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
     Generic,   Public  :: Sort_Data   => sort_data_int,   sort_data_real,  sort_data_char
!
     Procedure, Private ::                Quick_Sort_Int,  Quick_Sort_Real,  Quick_Sort_Char
     Generic,   Private :: Quick_Sort  => Quick_Sort_Int,  Quick_Sort_Real,  Quick_Sort_Char
!
     Procedure, Private ::                Binary_Sort_Int, Binary_Sort_Real, Binary_Sort_Char
     Generic,   Private :: Binary_Sort => Binary_Sort_Int, Binary_Sort_Real, Binary_Sort_Char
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
! Public: get the quick sort or binary sort keys
!****************************************************************************************************
!
     Module Pure Function get_Quick_Sort ( this ) Result ( ans )
       Implicit None
       Class ( Sort_Data ), Intent(in) :: this
       Integer(KIND=ikind)             :: ans
     End Function get_Quick_Sort
!
     Module Pure Function get_Binary_Sort ( this ) Result ( ans )
       Implicit None
       Class ( Sort_Data ), Intent(in) :: this
       Integer(KIND=ikind)             :: ans
     End Function get_Binary_Sort
!
!****************************************************************************************************
! Public: sort the data (Integer, Real, Character)
!****************************************************************************************************
!
     Module Pure Function sort_data_int ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                            Intent(in) :: this
       Integer(KIND=ikind),              Dimension(:), Intent(in) :: array_in
       Logical, Optional,                              Intent(in) :: High_to_Low
       Integer(KIND=ikind), Allocatable, Dimension(:)             :: array_out
     End Function sort_data_int
!
     Module Pure Function sort_data_real ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                            Intent(in) :: this
       Real(KIND=rkind),                 Dimension(:), Intent(in) :: array_in
       Logical, Optional,                              Intent(in) :: High_to_Low
       Real(KIND=rkind),    Allocatable, Dimension(:)             :: array_out
     End Function sort_data_real
!
     Module Pure Function sort_data_char ( this, array_in, High_to_Low ) Result ( array_out )
       Implicit None
       Class ( Sort_Data ),                         Intent(in) :: this
       Character(LEN=*),              Dimension(:), Intent(in) :: array_in
       Logical, Optional,                           Intent(in) :: High_to_Low
       Character(LEN=:), Allocatable, Dimension(:)             :: array_out
     End Function sort_data_char
!
!****************************************************************************************************
! Private: Quick Sort Algorithm
!****************************************************************************************************
!
     Module Pure Recursive Function Quick_Sort_Int ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                            Intent(in) :: this
       Integer(KIND=ikind),              Dimension(:), Intent(in) :: A
       Integer(KIND=ikind), Allocatable, Dimension(:)             :: B
     End Function Quick_Sort_Int
!
     Module Pure Recursive Function Quick_Sort_Real ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                         Intent(in) :: this
       Real(KIND=rkind),              Dimension(:), Intent(in) :: A
       Real(KIND=rkind), Allocatable, Dimension(:)             :: B
     End Function Quick_Sort_Real
!
     Module Pure Recursive Function Quick_Sort_Char ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                              Intent(in) :: this
       Character(LEN=*),                   Dimension(:), Intent(in) :: A
       Character(LEN=Len(A)), Allocatable, Dimension(:)             :: B
     End Function Quick_Sort_Char
!
!****************************************************************************************************
! Private: Binary Sort Algorithm
!****************************************************************************************************
!
     Module Pure Recursive Function Binary_Sort_Int ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                            Intent(in) :: this
       Integer(KIND=ikind),              Dimension(:), Intent(in) :: A
       Integer(KIND=ikind), Allocatable, Dimension(:)             :: B
     End Function Binary_Sort_Int
!
     Module Pure Recursive Function Binary_Sort_Real ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                         Intent(in) :: this
       Real(KIND=rkind),              Dimension(:), Intent(in) :: A
       Real(KIND=rkind), Allocatable, Dimension(:)             :: B
     End Function Binary_Sort_Real
!
     Module Pure Recursive Function Binary_Sort_Char ( this, A ) Result ( B )
       Implicit None
       Class ( Sort_Data ),                              Intent(in) :: this
       Character(LEN=*),                   Dimension(:), Intent(in) :: A
       Character(LEN=Len(A)), Allocatable, Dimension(:)             :: B
     End Function Binary_Sort_Char
!
!****************************************************************************************************
!
  End Interface
!
End Module sort_data_mod
