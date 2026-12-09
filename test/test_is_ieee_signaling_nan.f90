submodule (ieee_class_fortran_test) imp_test_is_ieee_signaling_nan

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


    module procedure test_is_ieee_signaling_nan

        call test_is_ieee_signaling_nan_real32
        call test_is_ieee_signaling_nan_real64
        call test_is_ieee_signaling_nan_real128

        print *, 'OK: is_ieee_signaling_nan'

    end procedure test_is_ieee_signaling_nan


    subroutine test_is_ieee_signaling_nan_real32

        if ( .not. is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_signaling_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_signaling_nan as real32) must be .true.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_quiet_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_quiet_nan as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_negative_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_inf as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_negative_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_normal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_negative_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_denormal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_negative_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_subnormal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_negative_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_zero as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_positive_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_zero as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_positive_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_subnormal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_positive_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_denormal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_positive_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_normal as real32) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real32 , ieee_positive_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_inf as real32) must be .false.'
        end if

    end subroutine test_is_ieee_signaling_nan_real32


    subroutine test_is_ieee_signaling_nan_real64

        if ( .not. is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_signaling_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_signaling_nan as real64) must be .true.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_quiet_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_quiet_nan as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_negative_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_inf as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_negative_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_normal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_negative_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_denormal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_negative_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_subnormal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_negative_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_zero as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_positive_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_zero as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_positive_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_subnormal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_positive_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_denormal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_positive_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_normal as real64) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real64 , ieee_positive_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_inf as real64) must be .false.'
        end if

    end subroutine test_is_ieee_signaling_nan_real64


    subroutine test_is_ieee_signaling_nan_real128

        if ( .not. is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_signaling_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_signaling_nan as real128) must be .true.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_quiet_nan ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_quiet_nan as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_negative_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_inf as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_negative_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_normal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_negative_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_denormal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_negative_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_subnormal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_negative_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_negative_zero as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_positive_zero ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_zero as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_positive_subnormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_subnormal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_positive_denormal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_denormal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_positive_normal ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_normal as real128) must be .false.'
        end if

        if ( is_ieee_signaling_nan( ieee_value( 0.0_real128 , ieee_positive_inf ) ) ) then
            error stop '; NG; is_ieee_signaling_nan(ieee_positive_inf as real128) must be .false.'
        end if

    end subroutine test_is_ieee_signaling_nan_real128

end submodule imp_test_is_ieee_signaling_nan
