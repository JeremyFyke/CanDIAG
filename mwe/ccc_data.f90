module ccc_data
  ! TODO
  ! - Introduce a function to grow ccc_data_array dynamically on demand
  ! - Use IBUF to properly initialize object fields, and also check
  !   that subsequent "adds" of data have a consistent IBUF.
  ! - Introduce functions to transform data, e.g. from 1D to 2D.
  use netcdf
  
  integer :: grid_size = 129*64
  
type, public :: ccc_data_array
    character(len=4)                          :: name=''
    real(kind=4), allocatable, dimension(:,:) :: data
    integer, allocatable, dimension(:)        :: time  ! array of times
    integer, allocatable, dimension(:)        :: level ! array of levels
    integer, dimension(8)                     :: IBUF  ! First IBUF 
    integer                                   :: nt    ! number of timesteps
    integer                                   :: nl    ! number of levels    
    integer                                   :: np    ! number of grid-points per level/time
  contains
    procedure :: add_data  => add_data  !initialize_array
    procedure :: to_netcdf => to_netcdf ! output to nc
end type ccc_data_array

contains

  !> Initialize and read a 1d array
subroutine add_data(self, varname, input_data, IBUF)
    class(ccc_data_array), intent(inout)   :: self
    character(len=*)  , intent(in)         :: varname       !< Name of the variable
    real, dimension(:), intent(in)         :: input_data    !> Data for the array
    real, dimension(:,:), allocatable      :: data2         !> Used to grow data dynamically
    integer                                :: tsize         !> num of existing time indices
    integer, dimension(8), intent(in)      :: IBUF          !< Regular CCCma IBUF
    integer, dimension(:), allocatable     :: time2         !? used to grow time
    
    if(allocated(self%data)) then
        ! If already allocated, allocate data2 growing time dimension by 1
        ! Then swap the data from self into data2, and add the incoming data
        tsize = size(self%data(0,:))          ! size of existing time dim
        allocate(data2(grid_size,tsize+1))    ! grow data2
        data2(:,1:tsize) = self%data          ! swap in data from self
        data2(:,tsize+1) = input_data(1:grid_size)         ! add new, incoming data
        deallocate(self%data)                 ! Swap new larger array back into self
        call move_alloc(data2, self%data)

        allocate(time2(tsize+1))
        time2(1:tsize) = self%time
        time2(tsize+1) = IBUF(2)
        deallocate(self%time)
        call move_alloc(time2, self%time)
        
        self%nt = self%nt + 1
    else
        ! If unallocated, allocate with size 1 for time    
        allocate(self%data(grid_size,1))
        allocate(self%time(1))
        self%time = IBUF(2)
        self%data(:,1) = input_data(1:grid_size)
        self%name = trim(varname)
        self%IBUF = IBUF
        self%nt = 1
        self%np = grid_size
    end if
end subroutine add_data

subroutine to_netcdf(self, file_name)

  implicit none
  
  class(ccc_data_array), intent(inout)   :: self
 
  ! This is the name of the data file we will create.
  character (len = *), intent(in) :: file_name 

  integer :: ncid

  ! We are writing 3D data (lon-lat-time)
  integer, parameter :: NDIMS = 3
  integer  :: NLATS, NLONS, NRECS
  integer  :: rec
  character (len = *), parameter :: LAT_NAME = "latitude"
  character (len = *), parameter :: LON_NAME = "longitude"
  character (len = *), parameter :: REC_NAME = "time"
  integer :: lon_dimid, lat_dimid, rec_dimid

  ! The start and count arrays will tell the netCDF library where to
  ! write our data.
  integer :: start(NDIMS), count(NDIMS)

  ! These program variables hold the latitudes and longitudes.
  real, allocatable, dimension(:) :: lats, lons
  integer :: lon_varid, lat_varid

  ! We will create two netCDF variables, one each for temperature and
  ! pressure fields.
  character (len = 4)  :: variable_name
  integer :: varid
  integer :: dimids(NDIMS)

  ! We recommend that each variable carry a "units" attribute.
  character (len = *), parameter :: UNITS = "units"
  character (len = *), parameter :: LAT_UNITS = "degrees_north"
  character (len = *), parameter :: LON_UNITS = "degrees_east"

  real, dimension(:,:,:), allocatable :: reshaped_data
  real step
  integer i
  
  ! Assign some variables and allocate as needed
  NRECS = self%nt
  NLONS = 129     ! hard coding, fix
  NLATS = 64      ! 
  variable_name = trim(self%name)
  allocate(lats(nlats), lons(nlons))

  ! hard code
  step = 360. / nlons
  do i = 1, nlons
     lons(i) = 0 + (i-1)*2.8125
  end do   
  step = 180. / nlats
  do i = 1, nlats
      lats(i) = -87.86 + (i-1)*2.767266
  end do
   
  ! hard reshape
  allocate(reshaped_data(nlons, nlats, nrecs))
  do rec = 1,nrecs
     reshaped_data(:,:,rec) = reshape(self%data(:,rec),(/nlons,nlats/))
  end do
  
  ! Create the file. 
  call check( nf90_create(FILE_NAME, nf90_clobber, ncid) )
  
  ! Define the dimensions. The record dimension is defined to have
  ! unlimited length - it can grow as needed. In this example it is
  ! the time dimension.
  call check( nf90_def_dim(ncid, LAT_NAME, NLATS, lat_dimid) )
  call check( nf90_def_dim(ncid, LON_NAME, NLONS, lon_dimid) )
  call check( nf90_def_dim(ncid, REC_NAME, NF90_UNLIMITED, rec_dimid) )

  ! Define the coordinate variables. We will only define coordinate
  ! variables for lat and lon.  Ordinarily we would need to provide
  ! an array of dimension IDs for each variable's dimensions, but
  ! since coordinate variables only have one dimension, we can
  ! simply provide the address of that dimension ID (lat_dimid) and
  ! similarly for (lon_dimid).
  call check( nf90_def_var(ncid, LAT_NAME, NF90_REAL, lat_dimid, lat_varid) )
  call check( nf90_def_var(ncid, LON_NAME, NF90_REAL, lon_dimid, lon_varid) )

  ! Assign units attributes to coordinate variables.
  call check( nf90_put_att(ncid, lat_varid, UNITS, LAT_UNITS) )
  call check( nf90_put_att(ncid, lon_varid, UNITS, LON_UNITS) )

  ! The dimids array is used to pass the dimids of the dimensions of
  ! the netCDF variables. 
  dimids = (/ lon_dimid, lat_dimid, rec_dimid /)

  ! Define the netCDF variables for the pressure and temperature data.
  call check( nf90_def_var(ncid, variable_name, NF90_REAL, dimids, varid) )

  ! Assign units attributes to the netCDF variables.
  !call check( nf90_put_att(ncid, varid, UNITS, PRES_UNITS) )

  ! End define mode.
  call check( nf90_enddef(ncid) )
  
  ! Write the coordinate variable data. This will put the latitudes
  ! and longitudes of our data grid into the netCDF file.
  call check( nf90_put_var(ncid, lat_varid, lats) )
  call check( nf90_put_var(ncid, lon_varid, lons) )
  
  ! These settings tell netcdf to write one timestep of data. (The
  ! setting of start(4) inside the loop below tells netCDF which
  ! timestep to write.)
  count = (/ NLONS, NLATS, 1 /)
  start = (/ 1, 1, 1 /)

  ! Write the pretend data. This will write our surface pressure and
  ! surface temperature data. The arrays only hold one timestep worth
  ! of data. We will just rewrite the same data for each timestep. In
  ! a real :: application, the data would change between timesteps.
  do rec = 1, NRECS
     start(3) = rec
     call check( nf90_put_var(ncid, varid, self%data(:,rec), start = start, &
                              count = count) )
  end do
  
  ! Close the file. This causes netCDF to flush all buffers and make
  ! sure your data are really written to disk.
  call check( nf90_close(ncid) )
  
contains
  subroutine check(status)
    integer, intent ( in) :: status
    
    if(status /= nf90_noerr) then 
      print *, trim(nf90_strerror(status))
      stop "Stopped"
    end if
  end subroutine check  
end subroutine to_netcdf  

end module ccc_data
