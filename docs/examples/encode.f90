program encode
!< Encode a string, a number and arrays into Base64: the values of the doctests of b64_encode.
use befor64
use penf
implicit none
character(len=:), allocatable :: code

call b64_init
call b64_encode(s='hello', code=code)
print '(A)', "'hello'               -> " // code
call b64_encode(n=1._R8P, code=code)
print '(A)', '1._R8P                -> ' // code
call b64_encode(n=[1._R8P, 2._R8P], code=code)
print '(A)', '[1._R8P, 2._R8P]      -> ' // code
call b64_encode(n=[2023_I4P, -24_I4P], code=code)
print '(A)', '[2023_I4P, -24_I4P]   -> ' // code
call b64_encode(s=['hello', 'world'], code=code)
print '(A)', "['hello', 'world']    -> " // code
endprogram encode
