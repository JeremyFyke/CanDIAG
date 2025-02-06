      program mlt

!     program mlt (x,       y,       z,       output   )
!              tape1=x, tape2=y, tape3=z, tape6=output ) 
!     ----------------------------------------------------------
!
!     Jul 03/03 - A.Irwin, F.Majaess (revised for F90 and Linux platforms)
!     Jan 29/92 - E. Chan    (convert Hollerith literals to ascii)
!     Dec 30/87 - F. Majaess (don't change name to ' MLT' in file Z if
!                             the names in files X and Y are identical).
!     May 12/83 - R.Laprise
!     Jan 01/81 - J.D.Henderson
!
! MLT - multiplies two real files
!
! Author  - J.D.Henderson
!
! Purpose - file arithmetic program  Z = X * Y
!           NOTE - X and Y must not be complex.
!
! INPUT FILES...
!      X = FIRST  INPUT FILE
!      Y = SECOND INPUT FILE
!
! OUTPUT FILE...
!      Z = PRODUCT X*Y
!-----------------------------------------------------------------------------
 
      use diag_sizes, only : SIZES_BLONP1xBLAT,
     &                       SIZES_BLONP1xBLATxNWORDIO

      implicit none

      logical :: ok, spec
      integer :: grid_kind, i, nc4to8, nff, nr, nwds

      real, dimension(SIZES_BLONP1xBLAT) :: a_array, b_array, c_array

      integer :: ibuf, idat, jbuf, jdat
      common /icom/ ibuf(8), idat(SIZES_BLONP1xBLATxNWORDIO) 
      common /jcom/ jbuf(8), jdat(SIZES_BLONP1xBLATxNWORDIO) 

      integer, parameter :: maxx=SIZES_BLONP1xBLATxNWORDIO

! ------------------------------------------------------------------------

      nff = 4 
      call jclpnt (nff, 1, 2, 3, 6)
      rewind 1
      rewind 2
      rewind 3

!     * Read the next pair of fields
      nr = 0
      !write(6,*) "mlt.f: calling getfld2 for a_array (BEGL)"

  140 call getfld2(1, a_array, -1, 0, 0, 0, ibuf, maxx, ok)
      if (.not. ok) then
        if (nr == 0) then
          call xit(' MLT', -1) 
        else
          write (6,6010) nr
          call xit(' MLT', 0)
        endif
      endif
      if (nr == 0) write(6,6025) ibuf

      !write(6,*) "mlt.f: calling getfld2 for b_array (FAREl)"
      call getfld2 (2, b_array, -1, 0, 0, 0, jbuf, maxx, ok)
      if (.not. ok) call xit(' MLT',-2) 
      if (nr == 0) write(6,6025) jbuf

!     * Make sure that the fields are real and the same size
 
      call cmplbl (0, ibuf, 0, jbuf, ok)
      if (.not. ok) then
        write(6,6025) ibuf, jbuf
        call xit(' MLT',-3) 
      endif

      grid_kind = ibuf(1)
      spec = ( grid_kind == nc4to8("SPEC") .or. 
     &         grid_kind == nc4to8("FOUR") )
      if (spec) call xit(' MLT',-4) 

!     * Multiply the fields
      nwds = ibuf(5) * ibuf(6)
      !write (6,*) "mlt.f: nwds =", nwds

      do i = 1, nwds
        c_array(i) = a_array(i) * b_array(i)
      enddo

!     * Save the result on file C
 
      if (ibuf(3) /= jbuf(3)) ibuf(3) = nc4to8(" MLT")
      call putfld2 (3, c_array, ibuf, maxx)
      if (nr == 0) write(6,6025) ibuf
      nr = nr + 1 
      go to 140 

! ---------------------------------------------------------------------
 6010 format(i6, 'mlt.f: pairs of records processed')
 6025 format(' ', a4, i10, 2x, a4, i10, 4i6)

      end program mlt
