      subroutine find (nf, kind, nt, name, lev, ok) 
!
! * JUL 26/92 - M.LAZARE. REPLACEMENT OF UNFORMATTED READ BY CALL TO FBUFFIN. 
! * MAR 16/92 - E.CHAN.   MODIFY FOR CCRN DATA WRITTEN IN 2-RECORD FORMAT)
! * MAY 27/83 - R.LAPRISE.
!
! * File NF is positioned so that the next field read will have the first four
! * words of its label equal to: KIND, NT, NAME, LEV.
! *
! * The corresponding test is omitted for any of them set to -1.
! * OK returns as false if the requested label is not found.
! * Note that the file is not rewound at any time.
! 
      implicit none

      logical, intent(out) :: ok
      integer, intent(in)  :: kind, lev, name, nf, nt
      integer, dimension(8) :: ib
  
      integer :: inext, k, len, nc4to8
!-------------------------------------------------------------------- 

      inext = nc4to8("NEXT")
      ok = .false.

 150  call fbuffin (nf, ib, -8, k, len)
      if (k >= 0) go to 250

      if (kind /= -1 .and. kind /= ib(1)) go to 150
      if (name /= -1 .and. name /= inext .and. name /= ib(3)) go to 150
      if (nt /= -1 .and. nt /= ib(2)) go to 150
      if (lev /= -1 .and. lev /= ib(4)) go to 150
!
!     * Backspace twice to be positioned before 8-word label.
      backspace nf
      backspace nf
      ok = .true.
!
 250  return
      end subroutine find
