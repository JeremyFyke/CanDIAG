PROGRAM candiag_mwe
  ! A minimal working example, which aims to produce monthly mean
  ! global surface temperature output. The steps are:
  ! - read, join and repack tiled files
  ! - extract and compute monthly mean ST, etc
  !
  ! The major difference between this and the standard CanDIAG is
  ! using a main program, and not writing every stage to file.
  !
  ! Neil Swart, September 2020 (against my better judgement).
  !
  ! TODO:
  !
  ! - listed by module, at the top
  ! - create "operations" module, that does a list of operations
  ! - enable different operations by field. Create separate cccdata objects
  !   for rebuilding, then for operations, and for output.
  ! - consider a type of namelist and/or xml like configuration.
  
  use ccc_data, only: ccc_data_array
  use rebuild, only: rebuild_gcm
  use operations, only: apply_processing
  
  implicit none
  character (len=4), dimension(3)                 :: variables        ! variables to process
  type(ccc_data_array), dimension(:), allocatable :: cccd_rebuild_array  ! for rebuilding
  type(ccc_data_array), dimension(:), allocatable :: cccd_ops_array      ! for operations
  type(ccc_data_array), dimension(:), allocatable :: cccd_out_array      ! for outputting  
  
  ! List of variables to process (only x-y-t grid variables currently work)
  variables = (/'  ST', ' PCP', 'OUFS'/)
  
  allocate(cccd_rebuild_array(size(variables)))
    
  call rebuild_gcm(file_prefix='OUTGCM555001', num_tiles=16, &
                   variables=variables, cccdata=cccd_rebuild_array)
  
  call apply_processing(cccdata_input=cccd_rebuild_array, &
                        cccdata_output=cccd_ops_array)

end program candiag_mwe
