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
  Integer(KIND=ikind), Dimension(n) :: IQS = [ 4_ikind,   3_ikind,   6_ikind,   1_ikind,   7_ikind,   5_ikind,   2_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: RQS = [ 4.0_rkind, 3.0_rkind, 6.0_rkind, 1.0_rkind, 7.0_rkind, 5.0_rkind, 2.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CQS = [ 'd',       'c',       'f',       'a',       'g',       'e',       'b'       ]
!
  Integer(KIND=ikind), Dimension(n) :: IQI = [ 4_ikind,   3_ikind,   6_ikind,   1_ikind,   7_ikind,   5_ikind,   2_ikind   ]
  Real   (KIND=rkind), Dimension(n) :: RQI = [ 4.0_rkind, 3.0_rkind, 6.0_rkind, 1.0_rkind, 7.0_rkind, 5.0_rkind, 2.0_rkind ]
  Character(LEN=1),    Dimension(n) :: CQI = [ 'd',       'c',       'f',       'a',       'g',       'e',       'b'       ]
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
! forward sort
!
  Call SD%sort_data ( IQS )
  Call SD%sort_data ( RQS )
  Call SD%sort_data ( CQS )
!
! backward sort
!
  Call SD%sort_data ( IQI, .true. )
  Call SD%sort_data ( RQI, .true. )
  Call SD%sort_data ( CQI, .true. )
!
! Checking each element
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'Integer '    // trim(base) // ci
     If ( IQS(i) .ne. IEP(i) ) Error Stop string
     string = 'Real '      // trim(base) // ci
     If ( RQS(i) .ne. REP(i) ) Error Stop string
     string = 'Character ' // trim(base) // ci
     If ( CQS(i) .ne. CEP(i) ) Error Stop string
  End Do
!
  Do i = 1, n
     Write ( ci, '(i1)' ) i
     string = 'Inverse Integer '    // trim(base) // ci
     If ( IQI(i) .ne. IEI(i) ) Error Stop string
     string = 'Inverse Real '      // trim(base) // ci
     If ( RQI(i) .ne. REI(i) ) Error Stop string
     string = 'Inverse Character ' // trim(base) // ci
     If ( CQI(i) .ne. CEI(i) ) Error Stop string
  End Do
!
! checking whole array
!
  If ( Any ( IQS .ne. IEP ) ) Error Stop "Integer Sort Failed on whole array"
  If ( Any ( RQS .ne. REP ) ) Error Stop "Real Sort Failed on whole array"
  If ( Any ( CQS .ne. CEP ) ) Error Stop "Character Sort Failed on whole array"
!
  If ( Any ( IQI .ne. IEI ) ) Error Stop "Inverse Integer Sort Failed on whole array"
  If ( Any ( RQI .ne. REI ) ) Error Stop "Inverse Real Sort Failed on whole array"
  If ( Any ( CQI .ne. CEI ) ) Error Stop "Inverse Character Sort Failed on whole array"
!
  Print *, "Test passed."
!
End Program test
