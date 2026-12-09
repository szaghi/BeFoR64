program roundtrip
!< Encode an array of reals, decode it back, compare the bits.
use befor64
use penf
implicit none
character(len=:), allocatable :: code
real(R8P)                     :: x(6), y(6)
integer                       :: i

x = [(1._R8P / i, i = 1, 6)]
call b64_init
call b64_encode(n=x, code=code)
call b64_decode(code=code, n=y)
print '(A,I0,A)', 'x(i) = 1/i, i = 1..6, real(R8P) -> ', storage_size(x) / 8 * size(x), ' bytes'
print '(A,I0,A)', 'b64_encode(n=x, code=code)      -> ', len(code), ' characters'
print '(A)', code
print '(A,L1)', 'b64_decode(code=code, n=y)      -> y bit for bit x: ', &
  all(transfer(y, 0_I8P, size(y)) == transfer(x, 0_I8P, size(x)))
endprogram roundtrip
