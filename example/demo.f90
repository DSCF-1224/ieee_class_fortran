program demo

    use, intrinsic :: iso_fortran_env, only: compiler_version
    use, intrinsic :: iso_fortran_env, only: compiler_options
    use, intrinsic :: iso_fortran_env, only: real32
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: iso_fortran_env, only: real128

    use, non_intrinsic :: ieee_class_fortran


    implicit none


    print '(A)', compiler_version()
    print '(A)', compiler_options()


    call demo_real32
    call demo_real64
    call demo_real128


    contains


    subroutine demo_real32

        real(real32) :: test_value

        print *
        call set_ieee_negative_inf  (test_value); print *, 'ieee_negative_inf  ', 'real32 ', test_value
        call set_ieee_negative_zero (test_value); print *, 'ieee_negative_zero ', 'real32 ', test_value
        call set_ieee_positive_zero (test_value); print *, 'ieee_positive_zero ', 'real32 ', test_value
        call set_ieee_positive_inf  (test_value); print *, 'ieee_positive_inf  ', 'real32 ', test_value
        call set_ieee_quiet_nan     (test_value); print *, 'ieee_quiet_nan     ', 'real32 ', test_value
        call set_ieee_signaling_nan (test_value); print *, 'ieee_signaling_nan ', 'real32 ', test_value

    end subroutine demo_real32


    subroutine demo_real64

        real(real64) :: test_value

        print *
        call set_ieee_negative_inf  (test_value); print *, 'ieee_negative_inf  ', 'real64 ', test_value
        call set_ieee_negative_zero (test_value); print *, 'ieee_negative_zero ', 'real64 ', test_value
        call set_ieee_positive_zero (test_value); print *, 'ieee_positive_zero ', 'real64 ', test_value
        call set_ieee_positive_inf  (test_value); print *, 'ieee_positive_inf  ', 'real64 ', test_value
        call set_ieee_quiet_nan     (test_value); print *, 'ieee_quiet_nan     ', 'real64 ', test_value
        call set_ieee_signaling_nan (test_value); print *, 'ieee_signaling_nan ', 'real64 ', test_value

    end subroutine demo_real64


    subroutine demo_real128

        real(real128) :: test_value

        print *
        call set_ieee_negative_inf  (test_value); print *, 'ieee_negative_inf  ', 'real128', test_value
        call set_ieee_negative_zero (test_value); print *, 'ieee_negative_zero ', 'real128', test_value
        call set_ieee_positive_zero (test_value); print *, 'ieee_positive_zero ', 'real128', test_value
        call set_ieee_positive_inf  (test_value); print *, 'ieee_positive_inf  ', 'real128', test_value
        call set_ieee_quiet_nan     (test_value); print *, 'ieee_quiet_nan     ', 'real128', test_value
        call set_ieee_signaling_nan (test_value); print *, 'ieee_signaling_nan ', 'real128', test_value

    end subroutine demo_real128

end program demo
