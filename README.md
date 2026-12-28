# arithmetic_geometric_mean_fortran

A Fortran library for computing the arithmetic-geometric mean (AGM) of two non-negative floating-point numbers.

[![CI](https://github.com/dscf-1224/arithmetic_geometric_mean_fortran/actions/workflows/ci.yml/badge.svg)](https://github.com/dscf-1224/arithmetic_geometric_mean_fortran/actions/workflows/ci.yml)

## Features

- [x] Support for `real32`, `real64`, and `real128` precision (`real128` only in the [`with_real128`][branch-with-real128] variant)
- [x] Elemental functions (works with scalars and arrays)
- [x] Two computation interfaces:
  - **Lightweight functions**: Fast computation returning only the final AGM value
  - **Type-bound methods**: Full computation with iteration history storage for convergence analysis
- [x] Single-file library for easy integration

## Requirements

Fortran compiler with support for:
- `iso_fortran_env` intrinsic module
  - `real32`, `real64` types (required)
  - `real128` type (optional, compiler-dependent)
- `ieee_arithmetic` intrinsic module
  - `ieee_invalid`
  - `ieee_is_finite`
  - `ieee_is_normal`
  - `ieee_quiet_nan`
  - `ieee_scalb`
  - `ieee_set_flag`
  - `ieee_unordered`
  - `ieee_value`

## Installation

The source is generated from `.fypp` files with [Fypp][fypp], in two variants, each published
on its own branch: [`default`][branch-default] (`real32` and `real64`) and
[`with_real128`][branch-with-real128] (adds `real128`). These branches contain the generated
`.f90` instead of the `.fypp` sources, so you do not need Fypp to use them.

### Option 1: Using fpm

To use this library within your [fpm](https://fpm.fortran-lang.org/) project, add the following to your package `fpm.toml` file, pointing at either branch:

```toml
[dependencies]
arithmetic_geometric_mean_fortran = { git = "https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran", branch = "default" }
```

Pin to a specific release instead of a branch by using its tag (e.g. `tag = "v0.6.0+default"`).

### Option 2: Manual Integration

Since this library consists of a single source file, you can

1. Download `arithmetic_geometric_mean_fortran.f90` from either the [`default`][src-default] or the [`with_real128`][src-with-real128] branch
2. Include it in your compilation

[fypp]: https://github.com/aradi/fypp
[branch-default]: https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/tree/default
[branch-with-real128]: https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/tree/with_real128
[src-default]: https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/blob/default/src/arithmetic_geometric_mean_fortran.f90
[src-with-real128]: https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/blob/with_real128/src/arithmetic_geometric_mean_fortran.f90

## API Reference

### Functions

|interface|description|
|:--------|:----------|
|[`arithmetic_geometric_mean`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/interface/arithmetic_geometric_mean.html)|Computes AGM **with** automatic input validation|
|[`arithmetic_geometric_mean_kernel`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/interface/arithmetic_geometric_mean_kernel.html)|Computes AGM **without** automatic input validation|

### Types

- [`arithmetic_geometric_mean_real32_type`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/type/arithmetic_geometric_mean_real32_type.html)
- [`arithmetic_geometric_mean_real64_type`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/type/arithmetic_geometric_mean_real64_type.html)
- [`arithmetic_geometric_mean_real128_type`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/type/arithmetic_geometric_mean_real128_type.html) (`with_real128` only)

Each type provides:

|procedure|type|description|
|:--------|:---|:----------|
|`compute`|subroutine|Type-bound subroutine that performs AGM computation and stores iteration history|
|[`max`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/interface/max.html)|interface|Extracts the larger of the two final values / of the two values at a specific iteration|
|[`min`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/interface/min.html)|interface|Extracts the smaller of the two final values / of the two values at a specific iteration|
|[`n_iter`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/proc/n_iter.html)|function|Returns the number of iterations performed|
|[`gap`](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/interface/gap.html)|interface|Extracts the final gap (a-g) / gap at a specific iteration|

## Examples

|program|description|
|:------|:----------|
|[`demo_basic_usage`](https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/blob/default/example/demo_basic_usage.f90)|Demonstrates both function and type-bound interfaces|
|[`demo_n_iter`](https://github.com/DSCF-1224/arithmetic_geometric_mean_fortran/blob/default/example/demo_n_iter.f90)|Shows how to access iteration history|

Run examples using fpm:

```bash
fpm run --example demo_basic_usage
fpm run --example demo_n_iter
fpm run --example  # Run all examples
```

The `--profile` subcommand is also available.

## Testing

On the `main` branch, generate the sources first (this requires [Fypp][fypp]):

```bash
./generate_sources.sh                 # default
./generate_sources.sh -DWITH_REAL128  # with_real128
```

For the `with_real128` variant, also change `branch = "default"` of `ieee_class_fortran` in `fpm.toml` to `branch = "with_real128"`.

Run tests using fpm:

```bash
fpm test --profile debug
```

```bash
fpm test --profile release
```

## Documentation 

[![Documentation](https://img.shields.io/badge/ford-Documentation%20-blueviolet.svg)](https://dscf-1224.github.io/arithmetic_geometric_mean_fortran/)

<!-- EOF -->
