program decode
!< Decode Base64 strings back into variables of the type the data has: the codes of the doctests of b64_decode.
use befor64
use penf
implicit none
character(len=5) :: word, words(2)
real(R8P)        :: x, xs(2)
integer(I4P)     :: n(2)

call b64_init
call b64_decode(code='aGVsbG8=', s=word)
print '(A)', 'aGVsbG8=                  character(5)  -> ' // word
call b64_decode(code='AAAAAAAA8D8=', n=x)
print '(A,F0.1)', 'AAAAAAAA8D8=              real(R8P)     -> ', x
call b64_decode(code='AAAAAAAA8D8AAAAAAAAAQA==', n=xs)
print '(A,F0.1,", ",F0.1)', 'AAAAAAAA8D8AAAAAAAAAQA==  real(R8P)     -> ', xs
call b64_decode(code='5wcAAOj///8=', n=n)
print '(A,I0,", ",I0)', '5wcAAOj///8=              integer(I4P)  -> ', n
call b64_decode(code='aGVsbG93b3JsZA==', s=words)
print '(A)', 'aGVsbG93b3JsZA==          character(5)  -> ' // words(1) // ', ' // words(2)
endprogram decode
