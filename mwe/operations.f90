module operations
  ! Apply statistical and other such operations to data. This is where the
  ! processing occurs that would historically have been codified in decks.
  ! TODO:
  
  use ccc_data, only: ccc_data_array
  use diag_sizes
  use stats, only: time_average
  
  implicit none
  private
  public apply_processing
  
contains

  subroutine apply_processing(cccdata_input, cccdata_output)
    type(ccc_data_array), dimension(:), intent(in)    :: cccdata_input
    type(ccc_data_array), dimension(:), intent(inout) :: cccdata_output

    ! Do operations here
    write(*,*) 'Applying operations...'

    call time_average(cccdata_input)
    
  end subroutine apply_processing
end module operations
