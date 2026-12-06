submodule (ieee_class_fortran_test) imp_test_preconditions

    use, intrinsic :: ieee_arithmetic, only: ieee_support_inf
    use, intrinsic :: ieee_arithmetic, only: ieee_support_nan


    implicit none


    contains


    module procedure test_preconditions

        if ( .not. ieee_support_inf( 0.0_real32 ) ) then
            error stop ' IEEE infinite value is NOT supported for `real(real32)`.'
        end if

        if ( .not. ieee_support_inf( 0.0_real64 ) ) then
            error stop ' IEEE infinite value is NOT supported for `real(real64)`.'
        end if

        if ( .not. ieee_support_inf( 0.0_real128 ) ) then
            error stop ' IEEE infinite value is NOT supported for `real(real128)`.'
        end if

        if ( .not. ieee_support_nan( 0.0_real32 ) ) then
            error stop ' IEEE NaN value is NOT supported for `real(real32)`.'
        end if

        if ( .not. ieee_support_nan( 0.0_real64 ) ) then
            error stop ' IEEE NaN value is NOT supported for `real(real64)`.'
        end if

        if ( .not. ieee_support_nan( 0.0_real128 ) ) then
            error stop ' IEEE NaN value is NOT supported for `real(real128)`.'
        end if

        print *, 'OK: preconditions'

    end procedure test_preconditions

end submodule imp_test_preconditions
