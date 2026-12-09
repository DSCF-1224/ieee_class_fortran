submodule (ieee_class_fortran_test) imp_test_set_ieee_negative_zero

    use, intrinsic :: ieee_arithmetic, only: ieee_signaling_nan
    use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_inf
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_normal
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_denormal
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_subnormal
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_zero
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_zero
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_subnormal
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_denormal
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_normal
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_inf
    use, intrinsic :: ieee_arithmetic, only: ieee_value


    implicit none


    contains


    module procedure test_set_ieee_negative_zero

        call test_set_ieee_negative_zero_real32
        call test_set_ieee_negative_zero_real64
        call test_set_ieee_negative_zero_real128
        call test_set_ieee_negative_zero_complex_real32
        call test_set_ieee_negative_zero_complex_real64
        call test_set_ieee_negative_zero_complex_real128

        print *, 'OK: set_ieee_negative_zero'

    end procedure test_set_ieee_negative_zero


    subroutine test_set_ieee_negative_zero_real32

        real(real32) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value) ) then
            error stop ' NG: is_ieee_negative_inf(real32 called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value) ) then
            error stop ' NG: is_ieee_negative_zero(real32 called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value) ) then
            error stop ' NG: is_ieee_either_zero(real32 called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value) ) then
            error stop ' NG: is_ieee_positive_zero(real32 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value) ) then
            error stop ' NG: is_ieee_positive_inf(real32 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value) ) then
            error stop ' NG: is_ieee_quiet_nan(real32 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value) ) then
            error stop ' NG: is_ieee_signaling_nan(real32 called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_real32


    subroutine test_set_ieee_negative_zero_real64

        real(real64) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value) ) then
            error stop ' NG: is_ieee_negative_inf(real64 called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value) ) then
            error stop ' NG: is_ieee_negative_zero(real64 called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value) ) then
            error stop ' NG: is_ieee_either_zero(real64 called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value) ) then
            error stop ' NG: is_ieee_positive_zero(real64 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value) ) then
            error stop ' NG: is_ieee_positive_inf(real64 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value) ) then
            error stop ' NG: is_ieee_quiet_nan(real64 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value) ) then
            error stop ' NG: is_ieee_signaling_nan(real64 called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_real64


    subroutine test_set_ieee_negative_zero_real128

        real(real128) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value) ) then
            error stop ' NG: is_ieee_negative_inf(real128 called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value) ) then
            error stop ' NG: is_ieee_negative_zero(real128 called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value) ) then
            error stop ' NG: is_ieee_either_zero(real128 called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value) ) then
            error stop ' NG: is_ieee_positive_zero(real128 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value) ) then
            error stop ' NG: is_ieee_positive_inf(real128 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value) ) then
            error stop ' NG: is_ieee_quiet_nan(real128 called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value) ) then
            error stop ' NG: is_ieee_signaling_nan(real128 called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_real128


    subroutine test_set_ieee_negative_zero_complex_real32

        complex(real32) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value%re) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real32)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%re) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real32)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%re) ) then
            error stop ' NG: is_ieee_either_zero(complex(real32)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%re) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real32)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%re) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real32)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%re) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real32)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%re) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real32)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_negative_inf(test_value%im) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real32)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%im) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real32)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%im) ) then
            error stop ' NG: is_ieee_either_zero(complex(real32)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%im) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real32)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%im) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real32)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%im) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real32)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%im) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real32)%im called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_complex_real32


    subroutine test_set_ieee_negative_zero_complex_real64

        complex(real64) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value%re) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real64)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%re) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real64)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%re) ) then
            error stop ' NG: is_ieee_either_zero(complex(real64)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%re) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real64)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%re) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real64)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%re) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real64)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%re) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real64)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_negative_inf(test_value%im) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real64)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%im) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real64)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%im) ) then
            error stop ' NG: is_ieee_either_zero(complex(real64)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%im) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real64)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%im) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real64)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%im) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real64)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%im) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real64)%im called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_complex_real64


    subroutine test_set_ieee_negative_zero_complex_real128

        complex(real128) :: test_value


        call set_ieee_negative_zero(test_value)


        if ( is_ieee_negative_inf(test_value%re) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real128)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%re) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real128)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%re) ) then
            error stop ' NG: is_ieee_either_zero(complex(real128)%re called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%re) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real128)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%re) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real128)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%re) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real128)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%re) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real128)%re called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_negative_inf(test_value%im) ) then
            error stop ' NG: is_ieee_negative_inf(complex(real128)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( .not. is_ieee_negative_zero(test_value%im) ) then
            error stop ' NG: is_ieee_negative_zero(complex(real128)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( .not. is_ieee_either_zero(test_value%im) ) then
            error stop ' NG: is_ieee_either_zero(complex(real128)%im called set_ieee_negative_zero) must be .true.'
        end if

        if ( is_ieee_positive_zero(test_value%im) ) then
            error stop ' NG: is_ieee_positive_zero(complex(real128)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_positive_inf(test_value%im) ) then
            error stop ' NG: is_ieee_positive_inf(complex(real128)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_quiet_nan(test_value%im) ) then
            error stop ' NG: is_ieee_quiet_nan(complex(real128)%im called set_ieee_negative_zero) must be .false.'
        end if

        if ( is_ieee_signaling_nan(test_value%im) ) then
            error stop ' NG: is_ieee_signaling_nan(complex(real128)%im called set_ieee_negative_zero) must be .false.'
        end if

    end subroutine test_set_ieee_negative_zero_complex_real128

end submodule imp_test_set_ieee_negative_zero
