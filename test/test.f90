program test

    use,     intrinsic :: iso_fortran_env         , only: compiler_options
    use,     intrinsic :: iso_fortran_env         , only: compiler_version
    use, non_intrinsic :: ieee_class_fortran_test


    implicit none


    print *, compiler_options()
    print *, compiler_version()

    call test_preconditions()
    call test_is_ieee_negative_inf()
    call test_is_ieee_negative_zero()
    call test_is_ieee_either_zero()
    call test_is_ieee_positive_zero()
    call test_is_ieee_positive_inf()
    call test_is_ieee_quiet_nan()
    call test_is_ieee_signaling_nan()
    call test_set_ieee_negative_inf()
    call test_set_ieee_negative_zero()
    call test_set_ieee_positive_zero()
    call test_set_ieee_positive_inf()
    call test_set_ieee_quiet_nan()
    call test_set_ieee_signaling_nan()
    call test_ieee_is_finite()
    call test_ieee_is_nan()
    call test_ieee_is_negative()

    print *, 'OK'

end program test
