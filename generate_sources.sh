#!/bin/sh -e
# Generates every .f90 source (src, test and example) from its .fypp.
# All of them are regenerated together, so that they always belong to the same
# variant: `fpm test` builds the examples as well as the tests.
#
# Usage: ./generate_sources.sh [fypp options...]
#   e.g. ./generate_sources.sh -DWITH_REAL128

cd "$(dirname "$0")"

cd src

fypp "$@" -F arithmetic_geometric_mean_fortran.fypp arithmetic_geometric_mean_fortran.f90

cd ../test

fypp "$@" -F check_both_negative.fypp  check_both_negative.f90
fypp "$@" -F check_infinity.fypp       check_infinity.f90
fypp "$@" -F check_invalid_flag.fypp   check_invalid_flag.f90
fypp "$@" -F check_nan.fypp            check_nan.f90
fypp "$@" -F check_nominal.fypp        check_nominal.f90
fypp "$@" -F check_one.fypp            check_one.f90
fypp "$@" -F check_opposite_signs.fypp check_opposite_signs.f90
fypp "$@" -F check_reference.fypp      check_reference.f90
fypp "$@" -F check_scaling.fypp        check_scaling.f90
fypp "$@" -F check_sum_overflow.fypp   check_sum_overflow.f90
fypp "$@" -F check_zero.fypp           check_zero.f90
fypp "$@" -F check_zero_and_infinity.fypp check_zero_and_infinity.f90

cd ../example

fypp "$@" -F demo_basic_usage.fypp demo_basic_usage.f90
fypp "$@" -F demo_n_iter.fypp      demo_n_iter.f90
