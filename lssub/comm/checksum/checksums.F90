!> Calculates integer-based checksums on multidimensional arrays. These
!! checksums can be summed globally and are order-invariant
module checksums

implicit none; private

integer, parameter :: default_integer_kind = 8
integer, parameter :: default_real_kind    = kind( 1. )
integer, parameter :: integer_4_mold       = 1_4
integer, parameter :: integer_8_mold       = 1_8

!> Checksums an ar
interface checksum
  module procedure checksum_array_real_4_1d,    &
                   checksum_array_real_8_1d,    &
                   checksum_array_complex_4_1d, &
                   checksum_array_complex_8_1d, &
                   checksum_array_integer_4_1d, &
                   checksum_array_integer_8_1d, &
                   checksum_array_real_4_2d,    &
                   checksum_array_real_8_2d,    &
                   checksum_array_complex_4_2d, &
                   checksum_array_complex_8_2d, &
                   checksum_array_integer_4_2d, &
                   checksum_array_integer_8_2d, &
                   checksum_array_real_4_3d,    &
                   checksum_array_real_8_3d,    &
                   checksum_array_complex_4_3d, &
                   checksum_array_complex_8_3d, &
                   checksum_array_integer_4_3d, &
                   checksum_array_integer_8_3d
end interface checksum

!> Returns the bitcount (Hamming distance) of a 32-bit/64-bit real, integer, and complex numbers
interface bitcount
    module procedure bitcount_real_4,    bitcount_real_8,    &
                     bitcount_integer_4, bitcount_integer_8, &
                     bitcount_complex_4, bitcount_complex_8
end interface bitcount

public :: checksum
public :: bitcount

contains

!> Checksum a 32-bit single precision 1d array
integer function checksum_array_real_4_1d( array, is_in, ie_in, halo ) result (chksum)
  real(kind=4), dimension(:) :: array   !< Array to be checksummed
  integer, optional          :: is_in   !< Starting index of array along i-dimension
  integer, optional          :: ie_in   !< Ending index of array along i-dimension
  integer, optional          :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_real_4_1d

!> Checksum a 64-bit double precision 1d array
integer function checksum_array_real_8_1d( array, is_in, ie_in, halo ) result (chksum)
  real(kind=8), dimension(:) :: array   !< Array to be checksummed
  integer, optional          :: is_in   !< Starting index of array along i-dimension
  integer, optional          :: ie_in   !< Ending index of array along i-dimension
  integer, optional          :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_real_8_1d

!> Checksum a 32-bit single precision complex 1d array
integer function checksum_array_complex_4_1d( array, is_in, ie_in, halo ) result (chksum)
  complex(kind=4), dimension(:) :: array   !< Array to be checksummed
  integer, optional             :: is_in   !< Starting index of array along i-dimension
  integer, optional             :: ie_in   !< Ending index of array along i-dimension
  integer, optional             :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_complex_4_1d

!> Checksum a 64-bit double precision complex 1d array
integer function checksum_array_complex_8_1d( array, is_in, ie_in, halo ) result (chksum)
  complex(kind=8), dimension(:) :: array   !< Array to be checksummed
  integer, optional             :: is_in   !< Starting index of array along i-dimension
  integer, optional             :: ie_in   !< Ending index of array along i-dimension
  integer, optional             :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_complex_8_1d

!> Checksum a 1d 32-bit integer 1d array
integer function checksum_array_integer_4_1d( array, is_in, ie_in, halo ) result (chksum)
  integer(kind=4), dimension(:) :: array   !< Array to be checksummed
  integer, optional             :: is_in   !< Starting index of array along i-dimension
  integer, optional             :: ie_in   !< Ending index of array along i-dimension
  integer, optional             :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_integer_4_1d

!> Checksum a 64-bit integer 1d array
integer function checksum_array_integer_8_1d( array, is_in, ie_in, halo ) result (chksum)
  integer(kind=8), dimension(:) :: array   !< Array to be checksummed
  integer, optional             :: is_in   !< Starting index of array along i-dimension
  integer, optional             :: ie_in   !< Ending index of array along i-dimension
  integer, optional             :: halo    !< The size of the halo

  include 'checksum_1d.inc'

end function checksum_array_integer_8_1d

!> Checksum a 32-bit single precision 2d array
integer function checksum_array_real_4_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  real(kind=4), dimension(:,:)    :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_real_4_2d

!> Checksum a 64-bit double precision 2d array
integer function checksum_array_real_8_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  real(kind=8), dimension(:,:)    :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_real_8_2d

!> Checksum a 32-bit single precision complex 2d array
integer function checksum_array_complex_4_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  complex(kind=4), dimension(:,:) :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_complex_4_2d

!> Checksum a 64-bit double precision complex 2d array
integer function checksum_array_complex_8_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  complex(kind=8), dimension(:,:) :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_complex_8_2d

!> Checksum a 2d 32-bit integer 2d array
integer function checksum_array_integer_4_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  integer(kind=4), dimension(:,:) :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_integer_4_2d

!> Checksum a 64-bit integer 2d array
integer function checksum_array_integer_8_2d( array, is_in, ie_in, js_in, je_in, halo ) result (chksum)
  integer(kind=8), dimension(:,:) :: array   !< Array to be checksummed
  integer, optional               :: is_in   !< Starting index of array along i-dimension
  integer, optional               :: ie_in   !< Ending index of array along i-dimension
  integer, optional               :: js_in   !< Starting index of array along j-dimension
  integer, optional               :: je_in   !< Ending index of array along j-dimension
  integer, optional               :: halo    !< The size of the halo

  include 'checksum_2d.inc'

end function checksum_array_integer_8_2d

!> Checksum a 32-bit single precision 3d array
integer function checksum_array_real_4_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  real(kind=4), dimension(:,:,:)    :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_real_4_3d

!> Checksum a 64-bit double precision 3d array
integer function checksum_array_real_8_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  real(kind=8), dimension(:,:,:)    :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_real_8_3d

!> Checksum a 32-bit single precision complex 3d array
integer function checksum_array_complex_4_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  complex(kind=4), dimension(:,:,:) :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_complex_4_3d

!> Checksum a 64-bit double precision complex 3d array
integer function checksum_array_complex_8_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  complex(kind=8), dimension(:,:,:) :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_complex_8_3d

!> Checksum a 3d 32-bit integer 3d array
integer function checksum_array_integer_4_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  integer(kind=4), dimension(:,:,:) :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_integer_4_3d

!> Checksum a 64-bit integer 3d array
integer function checksum_array_integer_8_3d( array, is_in, ie_in, js_in, je_in, ks_in, ke_in, halo ) result (chksum)
  integer(kind=8), dimension(:,:,:) :: array   !< Array to be checksummed
  integer, optional                 :: is_in   !< Starting index of array along i-dimension
  integer, optional                 :: ie_in   !< Ending index of array along i-dimension
  integer, optional                 :: js_in   !< Starting index of array along j-dimension
  integer, optional                 :: je_in   !< Ending index of array along j-dimension
  integer, optional                 :: ks_in   !< Starting index of array along k-dimension
  integer, optional                 :: ke_in   !< Ending index of array along k-dimension
  integer, optional                 :: halo    !< The size of the halo

  include 'checksum_3d.inc'

end function checksum_array_integer_8_3d

!> Count the number of bits that are '1' in the binary representation of a single-precision real number
elemental integer function bitcount_real_4( number )
  real(kind=4), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_real_4 = popcnt(transfer(number, integer_4_mold))

end function bitcount_real_4

!> Count the number of bits that are '1' in the binary representation of a double-precision real number
elemental integer function bitcount_real_8( number )
  real(kind=8), intent(in) :: number !< The double-precision number to be bitcounted

  bitcount_real_8 = popcnt(transfer(number, integer_8_mold))

end function bitcount_real_8

!> Count the number of bits that are '1' in the binary representation of a single-precision complex number. The
!! bitcount is 2*bitcount(realpart)+(bitcount(imagpart). Note the multiplication to detect if the real and
!! imaginary parts have been swapped
elemental integer function bitcount_complex_4( number )
  complex(kind=4), intent(in) :: number !< The single-precision complex number to be bitcounted

  bitcount_complex_4 = 2*popcnt(transfer(real(number), integer_4_mold))
  bitcount_complex_4 = bitcount_complex_4 + popcnt(transfer(aimag(number), integer_4_mold))

end function bitcount_complex_4

!> Count the number of bits that are '1' in the binary representation of a double-precision complex number. The
!! bitcount is 2*bitcount(realpart)+(bitcount(imagpart). Note the multiplication to detect if the real and
!! imaginary parts have been swapped
elemental integer function bitcount_complex_8( number )
  complex(kind=8), intent(in) :: number !< The double-precision complex number to be bitcounted

  bitcount_complex_8 = 2*popcnt(transfer(dreal(number), integer_8_mold))
  bitcount_complex_8 = bitcount_complex_8 + popcnt(transfer(dimag(number), integer_8_mold))

end function bitcount_complex_8

!> Count the number of bits that are '1' in the binary representation of a 32-bit integer
elemental integer function bitcount_integer_4( number )
  integer(kind=4), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_integer_4 = popcnt(number)

end function bitcount_integer_4

!> Count the number of bits that are '1' in the binary representation of a 64-bit integer
elemental integer function bitcount_integer_8( number )
  integer(kind=8), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_integer_8 = popcnt(number)

end function bitcount_integer_8

end module checksums
