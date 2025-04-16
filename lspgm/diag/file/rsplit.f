      program rsplit
!     program rsplit (in,       out1,     ...,       out88,      output   )
!                TAPE1=IN   TAPE11=OUT1,  ...,  TAPE98=OUT88  TAPE6=OUTPUT)
!     -----------------------------------------------------------------------
!
!     JAN 21/09 - S. KHARIN (FIX A BUG IN SKIPPING SUPERLABELS.
!                            INCREASE NUMBER OF FILES FROM 60 TO 88).
!
! RSPLIT  - Splits input file into individual output files per record,
!           up to a maximum 88 output files.
!
! AUTHOR  - S. KHARIN
!
! PURPOSE - SPLITS INPUT FILE IN UP TO 88 FILES, RECORD BY RECORD.
!           SUPERLABELS/CHAR ARE IGNORED.
!
! INPUT FILE...
!
!     IN = INPUT FILE.
!
! OUTPUT FILES...
!
!   OUT1 = IN(1), IN(N+1), IN(2N+1), ...
!   OUT2 = IN(2), IN(N+2), IN(2N+2), ...
!   ...
!   OUTN = IN(N), IN(2N),  IN(3N), ...
!          WHERE N IS THE NUMBER OF OUTPUT FILES.
!
!--------------------------------------------------------------------------
!
      use diag_sizes, only : SIZES_BLONP1xBLATxNWORDIO

      implicit none

      logical :: ok
      integer :: n, nc4to8, nf, nrec, nset

      integer, dimension(8) :: ibuf
      integer, dimension(SIZES_BLONP1xBLATxNWORDIO) :: idat
      common/icom/ ibuf, idat

      integer, parameter :: la=SIZES_BLONP1xBLATxNWORDIO

! ------------------------------------------------------------------------
      nf = 90
      !write(6,*) "rsplit: before jclpnt: nf =", nf
      call jclpnt(nf,1,11,12,13,14,15,16,17,18,19,20,
     1                 21,22,23,24,25,26,27,28,29,30,
     2                 31,32,33,34,35,36,37,38,39,40,
     3                 41,42,43,44,45,46,47,48,49,50,
     4                 51,52,53,54,55,56,57,58,59,60,
     5                 61,62,63,64,65,66,67,68,69,70,
     6                 71,72,73,74,75,76,77,78,79,80,
     7                 81,82,83,84,85,86,87,88,89,90,
     8                 91,92,93,94,95,96,97,98,6)

      !write(6,*) "rsplit: after jclpnt: nf =", nf
      nf = nf - 2
      write(6,6010) nf
      if (nf < 1) call xit('RSPLIT', -1)

      rewind 1
      do n = 1, nf
        rewind 10 + n
      enddo

      nrec = 0
      nset = 0

 100  continue
      write(6,*) "rsplit: before the loop over nf"
      do n = 1, nf
        write(6,'(a,3(2x,i4))') "rsplit: n, nrec, nset", n, nrec, nset

 110    call recget (1, -1, -1, -1, -1, ibuf, la, ok)
        call prtlab(ibuf)
        if (.not. ok) then
          write(6,6020) nrec, nset
          call prtlab(ibuf)

!         Abort if input file is not a multiple of the number of output files
          ! Meaning what? length of the input file? number of variables?

          if (nset == 0 .or. n /= 1) call xit('RSPLIT',-2)
          call prtlab(ibuf)
          call xit('RSPLIT', 0)
        endif

!       Skip superlabels or characters
        if(ibuf(1) == nc4to8("LABL") .or.
     +     ibuf(1) == nc4to8("CHAR")) goto 110
        nrec = nrec + 1
        if (nrec == 1) call prtlab(ibuf)

!       Save record
        call recput(10+n, ibuf)

      enddo

      nset =  nset + 1
      go to 100
! ----------------------------------------------------------------------------
 6010 format(' Split input file into ',i5,' files, record by record.')
 6020 format(' Processed records from input file :', i10/
     &       '     Saved records in  output files:', i10)
! ----------------------------------------------------------------------------
      end program rsplit
