#define FTYPE  CONCAT(ARRAYTYPE,ARRAYKIND)
#define FNAME1 CONCAT(checksum_array,FTYPE)
#define FNAME  CONCAT(FNAME1,2d)

!> Checksum a 2d array of type ARRAYTYPE and kind ARRAYKIND
integer(kind=int64) function FNAME( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  ARRAYTYPE(kind=ARRAYKIND), dimension(:,:) :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  integer :: is, ie, js, je
  logical :: indices_present

  indices_present = present(is_in) .or. present(ie_in) .or. &
                    present(js_in) .or. present(js_in)


  if (present(halo) .and. indices_present) &
    error stop "Checksumming accepts only index range OR halo size, and both were supplied"

  is = LBOUND(array,1)
  ie = UBOUND(array,1)
  js = LBOUND(array,2)
  je = UBOUND(array,2)

  if (present(is_in)) is = is_in
  if (present(ie_in)) ie = ie_in
  if (present(js_in)) js = js_in
  if (present(je_in)) je = je_in

  if (present(halo)) then
    is = is + halo
    ie = ie - halo
    js = js + halo
    je = je - halo
  endif

  chksum = SUM(bitcount(array(is:ie,js:je)))
end function FNAME
#undef ARRAYTYPE
#undef ARRAYKIND
#undef FTYPE
#undef FNAME1
#undef FNAME
