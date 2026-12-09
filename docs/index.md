---
layout: home

hero:
  name: BeFoR64
  text: Base64 encoding and decoding of Fortran's intrinsic types
  tagline: "Binary encoding For FoRtran in Base64: A KISS, pure Fortran 2003+ library: integers, reals, characters and unlimited polymorphic variables, scalars or rank-1 arrays, to and from Base64 strings in their binary representation, with one call each way."
  image:
    light: /logo.svg
    dark: /logo-dark.svg
    alt: BeFoR64 (Binary encoding For FoRtran in Base64), a cocoon reeled off into one thread and wound on a reel
  actions:
    - theme: brand
      text: Quick start
      link: /guide/
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: Usage
      link: /guide/usage
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/BeFoR64

features:
  - icon:
      light: /icons/types.svg
      dark: /icons/types-dark.svg
      width: 44
      height: 44
    title: All intrinsic types
    details: "Integers of kinds I1P, I2P, I4P and I8P, reals R4P and R8P (and R16P when built with PENF_R16P), characters: each encoded from the bytes it occupies in memory."
    link: /guide/features
    linkText: Features
  - icon:
      light: /icons/arrays.svg
      dark: /icons/arrays-dark.svg
      width: 44
      height: 44
    title: Scalars and arrays
    details: "Every type as a scalar or as a rank-1 array, with the same call: an array is encoded as one string, its elements one after the other."
    link: /guide/usage#integer-array
    linkText: Arrays
  - icon:
      light: /icons/encode.svg
      dark: /icons/encode-dark.svg
      width: 44
      height: 44
    title: One call to encode
    details: "b64_encode(n=..., code=...) for numbers, b64_encode(s=..., code=...) for strings: the code comes back in a character(len=:), allocatable string, padded with =."
    link: /guide/usage#encoding
    linkText: Encoding
  - icon:
      light: /icons/decode.svg
      dark: /icons/decode-dark.svg
      width: 44
      height: 44
    title: One call to decode
    details: "b64_decode(code=..., n=...) and b64_decode(code=..., s=...) fill a variable you declare: the type and the size of the data are yours to know."
    link: /guide/usage#decoding
    linkText: Decoding
  - icon:
      light: /icons/polymorphic.svg
      dark: /icons/polymorphic-dark.svg
      width: 44
      height: 44
    title: Unlimited polymorphic
    details: "b64_encode_up and b64_decode_up take a class(*) scalar or rank-1 array and dispatch on its dynamic type: the integers, R4P, R8P and characters."
    link: /guide/usage#unlimited-polymorphic
    linkText: Polymorphic
  - icon:
      light: /icons/pack.svg
      dark: /icons/pack-dark.svg
      width: 44
      height: 44
    title: Mixed kinds, one stream
    details: pack_data packs two arrays of different kinds (real/real, real/integer, integer/integer) into one integer(I1P) byte stream, encoded as one string.
    link: /guide/usage#encoding-heterogeneous-data
    linkText: Packing
  - icon:
      light: /icons/init.svg
      dark: /icons/init-dark.svg
      width: 44
      height: 44
    title: Pure Fortran, one dependency
    details: "Fortran 2003+, no C: PENF gives the kinds, b64_init initialises it once. Built with FoBiS, fpm or CMake; doctests run every procedure."
    link: /guide/install
    linkText: Installation
  - icon:
      light: /icons/foss.svg
      dark: /icons/foss-dark.svg
      width: 44
      height: 44
    title: Free and open source
    details: "GPL v3 for free software; BSD 2-Clause, BSD 3-Clause or MIT for any other use: pick the one that fits."
    link: /#license
    linkText: License
---

<script setup>
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Wrote one specific procedure per type and kind, then one generic name to hide them all.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
]
</script>

## Quick start

Build the library and run the doctests, or pull BeFoR64 into your own project.

::: code-group

```bash [Build and test]
git clone https://github.com/szaghi/BeFoR64 && cd BeFoR64
fobis fetch                                                   # PENF, the kinds
fobis build --mode static-gnu                                 # static/libbase64.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the doctests
```

```bash [One-line install]
# the latest release's installer: installs into ~/.local (options on the installation page)
curl -fsSL https://github.com/szaghi/BeFoR64/releases/latest/download/install.sh | bash
```

```ini [FoBiS dependency]
# fobos of your project; then: fobis fetch && fobis build
[dependencies]
deps_dir = src/third_party
PENF     = https://github.com/szaghi/PENF :: branch=master      # BeFoR64's own dependency: fobis fetch is not transitive
BeFoR64  = https://github.com/szaghi/BeFoR64 :: branch=master
```

```toml [fpm dependency]
# fpm.toml of your project
[dependencies]
BeFoR64 = { git = "https://github.com/szaghi/BeFoR64", branch = "master" }
```

:::

A string and an array of reals, out to Base64 and back (from `docs/examples/`):

```fortran
use befor64
use penf
character(len=:), allocatable :: code
real(R8P)                     :: x(6), y(6)
integer                       :: i

call b64_init                          ! once, before any encoding or decoding
call b64_encode(s='hello', code=code)  ! code = 'aGVsbG8='
x = [(1._R8P / i, i = 1, 6)]
call b64_encode(n=x, code=code)        ! 48 bytes in 64 characters
call b64_decode(code=code, n=y)        ! y equals x, bit for bit
```

> `b64_init` must be called at the very beginning of encode/decode operations (just once). The flag
> `is_b64_initialized` can be checked at any time to confirm the library is ready.

The [usage guide](/guide/usage) goes through every type, the polymorphic calls and the packing of mixed kinds; the
[installation page](/guide/install) has every way to build it (FoBiS, fpm, CMake, the installer's options); the
[API](/api/) lists every procedure and its arguments.

## Gallery

What the gallery examples print, run on the CPU with gfortran: `scripts/gallery.sh` builds the library, compiles and
runs `docs/examples/*.f90` and renders these windows from their output.

<div class="befor64-gallery">

<figure>

[![docs/examples/encode.f90 run: a string, a real, two arrays of numbers and an array of strings, each with its Base64 code](/gallery/encode.svg){.light-only}![docs/examples/encode.f90 run: a string, a real, two arrays of numbers and an array of strings, each with its Base64 code](/gallery/encode-dark.svg){.dark-only}](/guide/usage#encoding)

<figcaption>

**[Encode](/guide/usage#encoding)**: a string, numbers and arrays, one call each; the codes are those the doctests of
`b64_encode` check.

</figcaption>
</figure>

<figure>

[![docs/examples/decode.f90 run: the same codes decoded back into a character, real and integer variables](/gallery/decode.svg){.light-only}![docs/examples/decode.f90 run: the same codes decoded back into a character, real and integer variables](/gallery/decode-dark.svg){.dark-only}](/guide/usage#decoding)

<figcaption>

**[Decode](/guide/usage#decoding)**: the same codes back into typed variables; the type and the size are the
caller's.

</figcaption>
</figure>

<figure>

[![docs/examples/roundtrip.f90 run: six real(R8P) values, 48 bytes, encoded in 64 characters and decoded back bit for bit](/gallery/roundtrip.svg){.light-only}![docs/examples/roundtrip.f90 run: six real(R8P) values, 48 bytes, encoded in 64 characters and decoded back bit for bit](/gallery/roundtrip-dark.svg){.dark-only}](/guide/usage#round-trip)

<figcaption>

**[Round trip](/guide/usage#round-trip)**: 48 bytes of reals out to 64 characters and back, compared bit for bit.

</figcaption>
</figure>

</div>

## Usage

BeFoR64 exposes four public procedures and one flag:

| Symbol | Description |
|--------|-------------|
| `b64_init` | Initialise the library: call it once before any encode or decode |
| `is_b64_initialized` | Logical flag, true after `b64_init` |
| `b64_encode` / `b64_encode_up` | Encode an intrinsic or an unlimited polymorphic variable to Base64 |
| `b64_decode` / `b64_decode_up` | Decode a Base64 string back to an intrinsic or an unlimited polymorphic variable |
| `pack_data` | Pack two numeric arrays of different kinds into a byte stream, for a mixed-type encoding |

Heterogeneous data are packed first, then encoded:

```fortran
real(R8P)                     :: a(12)
real(R4P)                     :: b(7)
integer(I1P), allocatable     :: packed(:)
character(len=:), allocatable :: code

call pack_data(a1=a, a2=b, packed=packed)
call b64_encode(n=packed, code=code)
```

## Authors

<VPTeamMembers size="medium" :members="authors" />

Contributions are welcome: see the [contributing page](/guide/contributing).

## License

BeFoR64 is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](https://github.com/szaghi/BeFoR64/blob/master/LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](https://github.com/szaghi/BeFoR64/blob/master/LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](https://github.com/szaghi/BeFoR64/blob/master/LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](https://github.com/szaghi/BeFoR64/blob/master/LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
