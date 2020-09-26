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
    integer               :: output_funit ! output file unit
    integer               :: nt           ! number of timesteps
!    integer, dimension(8) :: IBUF         ! Legacy
    real, allocatable, dimension(:,:)  :: data_2d
    real, allocatable, dimension(:)    :: data_mean ! array to accumulate mean
    type(ccc_data_array), dimension(:), intent(in) :: cccdata
    type(ccc_data_array)                           :: cccdata_instance
    type(ccc_data_array)                           :: cccdata_result
    
    !CCC format related
    integer MAXX, K
    INTEGER IBL(28)
    CHARACTER SLABL*80
    EQUIVALENCE (IBL(9),SLABL)
    
    integer MACHINE,INTSIZE,ME32O64,INTEFLT,IDUMMY
    INTEGER IBUF,IDAT
    real output_array(SIZES_MAXLEVxBLONP1xBLAT)
    COMMON/ICOM/IBUF(8),IDAT(SIZES_BLONP1xBLATxNWORDIO)
!---------------------------------------------------------------------
    
    write(*,*) 'NCS in time_average'
    write(*,*) size(cccdata), cccdata(1)%name
    
    do ivar = 1, size(cccdata)
       cccdata_instance = cccdata(ivar)
       allocate(data_mean(cccdata_instance%np))
       nt = cccdata_instance%nt
       write(*,*) shape(data_mean), shape(cccdata_instance%data(:,i))
       ! loop over over time steps and accumulate into simple mean
       data_mean(:) = 0.e0
       do i=1, nt
          data_mean(:) = data_mean(:) + cccdata_instance%data(:,i) / nt
       end do   
       write(*,*) 'ncs after loop'

       ! create a result cccdata object and output to netcdf
       call cccdata_result%add_data(cccdata_instance%name, data_mean, &
                                    cccdata_instance%IBUF)

       call cccdata_result%to_netcdf(trim(cccdata_instance%name)//'_mean.nc')
       
       ! write to a CCCma format file for now for comparison.
       output_funit=1
       write(output_file, "(A)") trim(cccdata_instance%name)//'_timemean.cccma'
       open(unit=output_funit, file=output_file, form='UNFORMATTED', action='WRITE')
       rewind(output_funit)
       
       IBUF = cccdata_instance%IBUF
       IBUF(2) = nt ! alter time
       write(*,*) 'ncs after b4  putfld'
       MACHINE = ME32O64(IDUMMY)
       INTSIZE = INTEFLT(IDUMMY)
       MAXX=SIZES_BLONP1xBLATxNWORDIO

       output_array(:) = 0
       output_array(1:cccdata_instance%np) = data_mean(:)
       write(*,*) shape(output_array), MAXX
       write(*,*) IBUF
       call prtlab(IBUF)
       
       SLABL='    TIME-MEAN'
       !       CALL FBUFOUT(output_funit,IBL,10*MACHINE+8,K)
       CALL PUTFLD2(output_funit, output_array, IBUF, MAXX)
       !write(output_funit) IBUF
       write(*,*) 'ncs after after  putfld'
       close(output_funit)
       deallocate(data_mean)
    end do   
  end subroutine time_average  
  
end module stats
