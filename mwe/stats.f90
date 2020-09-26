module stats
  ! NCS 2020 this is a very simple set of stats operations,
  ! just to compute the time-average needed for the MWE.
  ! The code is roughly based on what is done in statsav.f,
  ! which is more comprehensive (also does file i/o etc).

  use ccc_data, only: ccc_data_array
  use diag_sizes
  
  public time_average
  contains
  
  subroutine time_average(cccdata)
    ! Compute a basic time mean. No masking. Equal weights.
    ! Assume time is in 2nd dimension of array, space in first.
    implicit none
    
    character (len=100)  :: output_file   ! CCC file to write result to (will be replace)
    integer               :: i            ! loop counter over time
    integer               :: ivar         ! loop counter over variables
    integer               :: nt           ! number of timesteps
!    integer, dimension(8) :: IBUF         ! Legacy
    real, allocatable, dimension(:,:)  :: data_2d
    real, allocatable, dimension(:)    :: data_mean ! array to accumulate mean
    type(ccc_data_array), dimension(:), intent(in) :: cccdata
    type(ccc_data_array)                           :: cccdata_instance
    type(ccc_data_array)                           :: cccdata_result
    
!---------------------------------------------------------------------
    
    write(*,*) 'Doing time_average'
    
    do ivar = 1, size(cccdata)
       cccdata_instance = cccdata(ivar)            ! The variable we deal with
       allocate(data_mean(cccdata_instance%np))    ! Allocate by size of grid
       nt = cccdata_instance%nt                    ! number of timesteps

       call cccdata_result%clear
       
       ! loop over over time steps and accumulate into simple mean
       data_mean(:) = 0.e0
       do i=1, nt
          data_mean(:) = data_mean(:) + cccdata_instance%data(:,i) / nt
       end do   

       ! create a result cccdata object and output to netcdf
       call cccdata_result%add_data(cccdata_instance%name, data_mean, &
                                    cccdata_instance%IBUF)

       call cccdata_result%to_netcdf(trim(cccdata_instance%name)//'_mean.nc')

       ! Alter the IBUF time to reflect the averaging and write
       cccdata_result%IBUF(2) = nt  
       call cccdata_result%to_cccma(trim(cccdata_instance%name)//'_mean.cccma')
       
       deallocate(data_mean)
    end do   
  end subroutine time_average  
  
end module stats
