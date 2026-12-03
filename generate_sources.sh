#!/bin/sh -e
# Generates every .f90 source (src, test and example) from its .fypp.
# All of them are regenerated together, so that they always belong to the same
# variant: `fpm test` builds the examples as well as the tests.
#
# Usage: ./generate_sources.sh [fypp options...]
#   e.g. ./generate_sources.sh -DWITH_REAL128

cd "$(dirname "$0")"

# Each .fypp is processed from within its own directory. This is required for
# test/: test.fypp and test_preconditions.fypp derive Fortran names from
# _THIS_FILE_, which would otherwise include the directory (e.g. "test/test").

cd src

fypp "$@" ieee_class_fortran.fypp ieee_class_fortran.f90

cd ../test

fypp "$@" -F          ieee_class_fortran_test.fypp ieee_class_fortran_test.f90
fypp "$@" -F          test_preconditions.fypp      test_preconditions.f90
fypp "$@" -F -DMODE=1 test_ieee_is_X.fypp          test_ieee_is_finite.f90
fypp "$@" -F -DMODE=2 test_ieee_is_X.fypp          test_ieee_is_nan.f90
fypp "$@" -F -DMODE=3 test_ieee_is_X.fypp          test_ieee_is_negative.f90
fypp "$@" -F -DMODE=1 test_is_ieee_X.fypp          test_is_ieee_negative_inf.f90
fypp "$@" -F -DMODE=2 test_is_ieee_X.fypp          test_is_ieee_negative_zero.f90
fypp "$@" -F -DMODE=3 test_is_ieee_X.fypp          test_is_ieee_either_zero.f90
fypp "$@" -F -DMODE=4 test_is_ieee_X.fypp          test_is_ieee_positive_zero.f90
fypp "$@" -F -DMODE=5 test_is_ieee_X.fypp          test_is_ieee_positive_inf.f90
fypp "$@" -F -DMODE=6 test_is_ieee_X.fypp          test_is_ieee_quiet_nan.f90
fypp "$@" -F -DMODE=7 test_is_ieee_X.fypp          test_is_ieee_signaling_nan.f90
fypp "$@" -F -DMODE=1 test_set_ieee_X.fypp         test_set_ieee_negative_inf.f90
fypp "$@" -F -DMODE=2 test_set_ieee_X.fypp         test_set_ieee_negative_zero.f90
fypp "$@" -F -DMODE=3 test_set_ieee_X.fypp         test_set_ieee_positive_zero.f90
fypp "$@" -F -DMODE=4 test_set_ieee_X.fypp         test_set_ieee_positive_inf.f90
fypp "$@" -F -DMODE=5 test_set_ieee_X.fypp         test_set_ieee_quiet_nan.f90
fypp "$@" -F -DMODE=6 test_set_ieee_X.fypp         test_set_ieee_signaling_nan.f90
fypp "$@" -F          test.fypp                    test.f90

cd ../example

fypp "$@" -F demo.fypp demo.f90
