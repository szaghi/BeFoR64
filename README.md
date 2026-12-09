<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)"  srcset="docs/public/logo-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg">
  <img src="docs/public/logo.svg" alt="BeFoR64, a cocoon reeled off into one thread and wound on a reel" width="320">
</picture>

#### *Base64 encoding and decoding of Fortran's intrinsic types*

### **B**inary **e**ncoding **Fo**r Fo**R**tran in Base**64**

> A KISS, pure Fortran 2003+ library: integers, reals, characters and unlimited polymorphic variables, scalars or
> rank-1 arrays, to and from Base64 strings in their binary representation, with one call each way.

[![Version](https://img.shields.io/github/v/release/szaghi/BeFoR64?label=version)](https://github.com/szaghi/BeFoR64/releases)
[![CI](https://github.com/szaghi/BeFoR64/actions/workflows/ci.yml/badge.svg)](https://github.com/szaghi/BeFoR64/actions/workflows/ci.yml)
[![Fortran](https://img.shields.io/badge/Fortran-modern-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org/)
[![License: GPL v3](https://img.shields.io/badge/license-GPL%20v3-blue)](LICENSE.gpl3.md)
[![License: BSD-2](https://img.shields.io/badge/license-BSD--2--Clause-blue)](LICENSE.bsd-2.md)
[![License: BSD-3](https://img.shields.io/badge/license-BSD--3--Clause-blue)](LICENSE.bsd-3.md)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.mit.md)

<div>
<table>
<tr>
<td><b>🔢 All intrinsic types</b><br><sub>Integers of kinds <code>I1P</code>, <code>I2P</code>, <code>I4P</code> and <code>I8P</code>, reals <code>R4P</code> and <code>R8P</code> (and <code>R16P</code> when built with <code>PENF_R16P</code>), characters: each encoded from the bytes it occupies in memory. <a href="https://szaghi.github.io/BeFoR64/guide/features">Features</a></sub></td>
<td><b>📐 Scalars and arrays</b><br><sub>Every type as a scalar or as a rank-1 array, with the same call: an array is encoded as one string, its elements one after the other. <a href="https://szaghi.github.io/BeFoR64/guide/usage#integer-array">Arrays</a></sub></td>
</tr>
<tr>
<td><b>🔐 One call to encode</b><br><sub><code>b64_encode(n=..., code=...)</code> for numbers, <code>b64_encode(s=..., code=...)</code> for strings: the code comes back in a <code>character(len=:), allocatable</code> string, padded with <code>=</code>. <a href="https://szaghi.github.io/BeFoR64/guide/usage#encoding">Encoding</a></sub></td>
<td><b>🔓 One call to decode</b><br><sub><code>b64_decode(code=..., n=...)</code> and <code>b64_decode(code=..., s=...)</code> fill a variable you declare: the type and the size of the data are yours to know. <a href="https://szaghi.github.io/BeFoR64/guide/usage#decoding">Decoding</a></sub></td>
</tr>
<tr>
<td><b>🧩 Unlimited polymorphic</b><br><sub><code>b64_encode_up</code> and <code>b64_decode_up</code> take a <code>class(*)</code> scalar or rank-1 array and dispatch on its dynamic type: the integers, <code>R4P</code>, <code>R8P</code> and characters. <a href="https://szaghi.github.io/BeFoR64/guide/usage#unlimited-polymorphic">Polymorphic</a></sub></td>
<td><b>📦 Mixed kinds, one stream</b><br><sub><code>pack_data</code> packs two arrays of different kinds (real/real, real/integer, integer/integer) into one <code>integer(I1P)</code> byte stream, encoded as one string. <a href="https://szaghi.github.io/BeFoR64/guide/usage#encoding-heterogeneous-data">Packing</a></sub></td>
</tr>
<tr>
<td><b>⚙️ Pure Fortran, one dependency</b><br><sub>Fortran 2003+, no C: PENF gives the kinds, <code>b64_init</code> initialises it once. Built with FoBiS, fpm or CMake; doctests run every procedure. <a href="https://szaghi.github.io/BeFoR64/guide/install">Installation</a></sub></td>
<td><b>🔓 Free and open source</b><br><sub>GPL v3 for free software; BSD 2-Clause, BSD 3-Clause or MIT for any other use: pick the one that fits. <a href="https://szaghi.github.io/BeFoR64/#license">License</a></sub></td>
</tr>
</table>
</div>

<table>
<tr>
<td width="33%"><a href="https://szaghi.github.io/BeFoR64/guide/usage#encoding"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/encode-dark.svg"><img src="docs/public/gallery/encode.svg" alt="docs/examples/encode.f90 run: a string, a real, two arrays of numbers and an array of strings, each with its Base64 code"></picture></a><br><sub><b>Encode</b>: a string, numbers and arrays, one call each</sub></td>
<td width="33%"><a href="https://szaghi.github.io/BeFoR64/guide/usage#decoding"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/decode-dark.svg"><img src="docs/public/gallery/decode.svg" alt="docs/examples/decode.f90 run: the same codes decoded back into a character, real and integer variables"></picture></a><br><sub><b>Decode</b>: the same codes back into typed variables</sub></td>
<td width="33%"><a href="https://szaghi.github.io/BeFoR64/guide/usage#round-trip"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/roundtrip-dark.svg"><img src="docs/public/gallery/roundtrip.svg" alt="docs/examples/roundtrip.f90 run: six real(R8P) values, 48 bytes, encoded in 64 characters and decoded back bit for bit"></picture></a><br><sub><b>Round trip</b>: 48 bytes of reals out and back, bit for bit</sub></td>
</tr>
</table>

**[Full documentation](https://szaghi.github.io/BeFoR64/)**: [start](https://szaghi.github.io/BeFoR64/guide/) · [installation](https://szaghi.github.io/BeFoR64/guide/install) · [usage](https://szaghi.github.io/BeFoR64/guide/usage) · [API](https://szaghi.github.io/BeFoR64/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/BeFoR64 && cd BeFoR64
fobis fetch                                                   # PENF, the kinds
fobis build --mode static-gnu                                 # static/libbase64.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the doctests
```

or download and build it in one line, with the latest release's installer (it installs into `~/.local`; the
[installation page](https://szaghi.github.io/BeFoR64/guide/install) has its options):

```bash
curl -fsSL https://github.com/szaghi/BeFoR64/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir = src/third_party
PENF     = https://github.com/szaghi/PENF :: branch=master      # BeFoR64's own dependency: fobis fetch is not transitive
BeFoR64  = https://github.com/szaghi/BeFoR64 :: branch=master
```

or as an fpm dependency, in your `fpm.toml`:

```toml
[dependencies]
BeFoR64 = { git = "https://github.com/szaghi/BeFoR64", branch = "master" }
```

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

The [usage guide](https://szaghi.github.io/BeFoR64/guide/usage) goes through every type, the polymorphic calls and the
packing of mixed kinds; the [API](https://szaghi.github.io/BeFoR64/api/) lists every procedure and its arguments.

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

**[Stefano Zaghi](https://github.com/szaghi)**
> *Chief Yak Shaver & Serial Library Resurrector* — wrote one specific procedure per type and kind, then one generic name to hide them all

Contributions are welcome: see the [contributing page](https://szaghi.github.io/BeFoR64/guide/contributing).

## License

BeFoR64 is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
