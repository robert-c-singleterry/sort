Program test
!
  Use kind_parameters_mod
  Use sort_data_mod
!
  Implicit None
!
  Integer(KIND=ikind), Parameter :: n = 7
!
  Integer(KIND=ikind) :: i
  Character(LEN=1)    :: ci
  Character(LEN=1024) :: string, base = 'Sort Failed on element #'
!
! Arrays to sort - S = forward, I = backward
!
  Integer(KIND=ikind), Dimension(n) :: IQS_out, IQS_in = [ 4_ikind,   3_ikind,   6_ikind,   1_ikind,   7_ikind,   5_ikind,   2_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: RQS_out, RQS_in = [ 4.0_rkind, 3.0_rkind, 6.0_rkind, 1.0_rkind, 7.0_rkind, 5.0_rkind, 2.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CQS_out, CQS_in = [ 'd',       'c',       'f',       'a',       'g',       'e',       'b'       ]
!
  Integer(KIND=ikind), Dimension(n) :: IQI_out, IQI_in = [ 4_ikind,   3_ikind,   6_ikind,   1_ikind,   7_ikind,   5_ikind,   2_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: RQI_out, RQI_in = [ 4.0_rkind, 3.0_rkind, 6.0_rkind, 1.0_rkind, 7.0_rkind, 5.0_rkind, 2.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CQI_out, CQI_in = [ 'd',       'c',       'f',       'a',       'g',       'e',       'b'       ]
!
  Type ( Sort_Data ) :: SD
!
! Answers - P = forward, I = backward
!
  Integer(KIND=ikind), Dimension(n) :: IEP = [ 1_ikind,   2_ikind,   3_ikind,   4_ikind,   5_ikind,   6_ikind,   7_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: REP = [ 1.0_rkind, 2.0_rkind, 3.0_rkind, 4.0_rkind, 5.0_rkind, 6.0_rkind, 7.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CEP = [ 'a',       'b',       'c',       'd',       'e',       'f',       'g'       ]
!
  Integer(KIND=ikind), Dimension(n) :: IEI = [ 7_ikind,   6_ikind,   5_ikind,   4_ikind,   3_ikind,   2_ikind,   1_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: REI = [ 7.0_rkind, 6.0_rkind, 5.0_rkind, 4.0_rkind, 3.0_rkind, 2.0_rkind, 1.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CEI = [ 'g',       'f',       'e',       'd',       'c',       'b',       'a'       ]
!
!****************************************************************************************************
! Set the method to Quick Sort
!****************************************************************************************************
!
  If ( .not. SD%set_Method ( SD%get_Quick_Sort() ) ) Error Stop "set_Method failed to set Quick Sort"
!
! forward sort (low to high)
!
  IQS_out = SD%sort_data ( IQS_in )
  RQS_out = SD%sort_data ( RQS_in )
  CQS_out = SD%sort_data ( CQS_in )
!
! backward sort (high to low)
!
  IQI_out = SD%sort_data ( IQI_in, .true. )
  RQI_out = SD%sort_data ( RQI_in, .true. )
  CQI_out = SD%sort_data ( CQI_in, .true. )
!
! Checking each element
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'QS Integer '    // trim(base) // ci
     If ( IQS_out(i) .ne. IEP(i) ) Error Stop string
     string = 'QS Real '      // trim(base) // ci
     If ( RQS_out(i) .ne. REP(i) ) Error Stop string
     string = 'QS Character ' // trim(base) // ci
     If ( CQS_out(i) .ne. CEP(i) ) Error Stop string
  End Do
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'QS Inverse Integer '    // trim(base) // ci
     If ( IQI_out(i) .ne. IEI(i) ) Error Stop string
     string = 'QS Inverse Real '      // trim(base) // ci
     If ( RQI_out(i) .ne. REI(i) ) Error Stop string
     string = 'QS Inverse Character ' // trim(base) // ci
     If ( CQI_out(i) .ne. CEI(i) ) Error Stop string
  End Do
!
! checking whole array
!
  If ( Any ( IQS_out .ne. IEP ) ) Error Stop "QS Integer Sort Failed on whole array"
  If ( Any ( RQS_out .ne. REP ) ) Error Stop "QS Real Sort Failed on whole array"
  If ( Any ( CQS_out .ne. CEP ) ) Error Stop "Qs Character Sort Failed on whole array"
!
  If ( Any ( IQI_out .ne. IEI ) ) Error Stop "QS Inverse Integer Sort Failed on whole array"
  If ( Any ( RQI_out .ne. REI ) ) Error Stop "QS Inverse Real Sort Failed on whole array"
  If ( Any ( CQI_out .ne. CEI ) ) Error Stop "QS Inverse Character Sort Failed on whole array"
!
!****************************************************************************************************
! Set the method to Binary Sort
!****************************************************************************************************
!
  If ( .not. SD%set_Method ( SD%get_Binary_Sort() ) ) Error Stop "set_Method failed to set Binary Sort"
!
! forward sort (low to high)
!
  IQS_out = SD%sort_data ( IQS_in )
  RQS_out = SD%sort_data ( RQS_in )
  CQS_out = SD%sort_data ( CQS_in )
!
! backward sort (high to low)
!
  IQI_out = SD%sort_data ( IQI_in, .true. )
  RQI_out = SD%sort_data ( RQI_in, .true. )
  CQI_out = SD%sort_data ( CQI_in, .true. )
!
! Checking each element
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'BS Integer '    // trim(base) // ci
     If ( IQS_out(i) .ne. IEP(i) ) Error Stop string
     string = 'BS Real '      // trim(base) // ci
     If ( RQS_out(i) .ne. REP(i) ) Error Stop string
     string = 'BS Character ' // trim(base) // ci
     If ( CQS_out(i) .ne. CEP(i) ) Error Stop string
  End Do
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'BS Inverse Integer '    // trim(base) // ci
     If ( IQI_out(i) .ne. IEI(i) ) Error Stop string
     string = 'BS Inverse Real '      // trim(base) // ci
     If ( RQI_out(i) .ne. REI(i) ) Error Stop string
     string = 'BS Inverse Character ' // trim(base) // ci
     If ( CQI_out(i) .ne. CEI(i) ) Error Stop string
  End Do
!
! checking whole array
!
  If ( Any ( IQS_out .ne. IEP ) ) Error Stop "BS Integer Sort Failed on whole array"
  If ( Any ( RQS_out .ne. REP ) ) Error Stop "BS Real Sort Failed on whole array"
  If ( Any ( CQS_out .ne. CEP ) ) Error Stop "BS Character Sort Failed on whole array"
!
  If ( Any ( IQI_out .ne. IEI ) ) Error Stop "BS Inverse Integer Sort Failed on whole array"
  If ( Any ( RQI_out .ne. REI ) ) Error Stop "BS Inverse Real Sort Failed on whole array"
  If ( Any ( CQI_out .ne. CEI ) ) Error Stop "BS Inverse Character Sort Failed on whole array"
!
  Print *, "Test passed."
!
End Program test
