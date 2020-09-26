PROGRAM candiag_mwe
  ! A minimal working example, which aims to produce monthly mean
  ! global surface temperature output. The steps are:
  ! - read, join and repack tiled files
  ! - extract and compute monthly mean ST
  !
  ! The major difference between this and the standard CanDIAG is
  ! using a main program, and not writing every stage to file.
  !
  ! Neil Swart, September 2020 (against my better judgement).
  
  use rebuild, only: rebuild_gcm
!  use select,  only: select_inline
  use stats, only: time_average
  use ccc_data, only: ccc_data_array
  
  implicit none
  character (len=4), dimension(3)                 :: variables  ! variables to process
  type(ccc_data_array), dimension(:), allocatable :: cccdata    ! data structure

  ! List of variables to process (only x-y-t grid variables currently work)
  variables = (/'  ST', ' PCP', 'OUFS'/)
  
  allocate(cccdata(size(variables)))
  call rebuild_gcm(file_prefix='OUTGCM555001', num_tiles=16, variables=variables, &
                   cccdata=cccdata)
  call time_average(cccdata)

end program candiag_mwe
