!> Calculates integer-based checksums on multidimensional arrays. These
!! checksums can be summed globally and are order-invariant
module checksums

use iso_fortran_env, only : int32, int64, real32, real64

implicit none; private

integer, parameter :: complex32 = real32
integer, parameter :: complex64 = real64

integer, parameter :: integer_4_mold       = 1_4
integer, parameter :: integer_8_mold       = 1_8

!> Checksums an ar
interface checksum
  module procedure checksum_array_real32_1d,    &
                   checksum_array_real64_1d,    &
                   checksum_array_complex32_1d, &
                   checksum_array_complex64_1d, &
                   checksum_array_int32_1d,     &
                   checksum_array_int64_1d,     &
                   checksum_array_real32_2d,    &
                   checksum_array_real64_2d,    &
                   checksum_array_complex32_2d, &
                   checksum_array_complex64_2d, &
                   checksum_array_int32_2d,     &
                   checksum_array_int64_2d,     &
                   checksum_array_real32_3d,    &
                   checksum_array_real64_3d,    &
                   checksum_array_complex32_3d, &
                   checksum_array_complex64_3d, &
                   checksum_array_int32_3d,     &
                   checksum_array_int64_3d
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

! Thank you stackoverflow https://stackoverflow.com/questions/23706742/template-in-fortran
#define PASTE(X)         X
#define PASTE2(X)        PASTE(X)_
#define CONCATHELP(X, Y) PASTE2(X)Y
#define CONCAT(X, Y)     CONCATHELP(X,Y)

#define ARRAYTYPE real
#define ARRAYKIND real32
#include "checksum_1d.inc"

#define ARRAYTYPE real
#define ARRAYKIND real64
#include "checksum_1d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex32
#include "checksum_1d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex64
#include "checksum_1d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int32
#include "checksum_1d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int64
#include "checksum_1d.inc"

#define ARRAYTYPE real
#define ARRAYKIND real32
#include "checksum_2d.inc"

#define ARRAYTYPE real
#define ARRAYKIND real64
#include "checksum_2d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex32
#include "checksum_2d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex64
#include "checksum_2d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int32
#include "checksum_2d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int64
#include "checksum_2d.inc"

#define ARRAYTYPE real
#define ARRAYKIND real32
#include "checksum_3d.inc"

#define ARRAYTYPE real
#define ARRAYKIND real64
#include "checksum_3d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex32
#include "checksum_3d.inc"

#define ARRAYTYPE complex
#define ARRAYKIND complex64
#include "checksum_3d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int32
#include "checksum_3d.inc"

#define ARRAYTYPE integer
#define ARRAYKIND int64
#include "checksum_3d.inc"

!> Count the number of bits that are '1' in the binary representation of a single-precision real number
elemental integer(kind=int64) function bitcount_real_4( number )
  real(kind=real32), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_real_4 = popcnt(transfer(number, integer_4_mold))

end function bitcount_real_4

!> Count the number of bits that are '1' in the binary representation of a double-precision real number
elemental integer(kind=int64) function bitcount_real_8( number )
  real(kind=real64), intent(in) :: number !< The double-precision number to be bitcounted

  bitcount_real_8 = popcnt(transfer(number, integer_8_mold))

end function bitcount_real_8

!> Count the number of bits that are '1' in the binary representation of a single-precision complex number. The
!! bitcount is 2*bitcount(realpart)+(bitcount(imagpart). Note the multiplication to detect if the real and
!! imaginary parts have been swapped
elemental integer(kind=int64) function bitcount_complex_4( number )
  complex(kind=complex32), intent(in) :: number !< The single-precision complex number to be bitcounted

  bitcount_complex_4 = 2*popcnt(transfer(real(number), integer_4_mold))
  bitcount_complex_4 = bitcount_complex_4 + popcnt(transfer(aimag(number), integer_4_mold))

end function bitcount_complex_4

!> Count the number of bits that are '1' in the binary representation of a double-precision complex number. The
!! bitcount is 2*bitcount(realpart)+(bitcount(imagpart). Note the multiplication to detect if the real and
!! imaginary parts have been swapped
elemental integer(kind=int64) function bitcount_complex_8( number )
  complex(kind=complex64), intent(in) :: number !< The double-precision complex number to be bitcounted

  bitcount_complex_8 = 2*popcnt(transfer(dreal(number), integer_8_mold))
  bitcount_complex_8 = bitcount_complex_8 + popcnt(transfer(dimag(number), integer_8_mold))

end function bitcount_complex_8

!> Count the number of bits that are '1' in the binary representation of a 32-bit integer
elemental integer(kind=int64) function bitcount_integer_4( number )
  integer(kind=int32), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_integer_4 = popcnt(number)

end function bitcount_integer_4

!> Count the number of bits that are '1' in the binary representation of a 64-bit integer
elemental integer(kind=int64) function bitcount_integer_8( number )
  integer(kind=int64), intent(in) :: number !< The single-precision number to be bitcounted

  bitcount_integer_8 = popcnt(number)

end function bitcount_integer_8

#undef PASTE(X)
#undef PASTE2(X)
#undef CONCATHELP(X, Y)
#undef CONCAT(X, Y)

end module checksums
