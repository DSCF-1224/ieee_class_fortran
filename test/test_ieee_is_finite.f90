submodule (ieee_class_fortran_test) imp_test_ieee_is_finite

    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite


    implicit none


    contains


    module procedure test_ieee_is_finite

        call test_ieee_is_finite_real32
        call test_ieee_is_finite_real64
        call test_ieee_is_finite_real128

        print *, 'OK: ieee_is_finite'

    end procedure test_ieee_is_finite


    subroutine test_ieee_is_finite_real32()


        block

            real(real32) :: test_real32

            call set_ieee_negative_inf(test_real32)

            if ( ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_negative_inf(test_real32) must be .false.'
            end if

        end block


        block

            real(real32) :: test_real32

            call set_ieee_negative_zero(test_real32)

            if ( .not. ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_negative_zero(test_real32) must be .true.'
            end if

        end block


        block

            real(real32) :: test_real32

            call set_ieee_positive_zero(test_real32)

            if ( .not. ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_positive_zero(test_real32) must be .true.'
            end if

        end block


        block

            real(real32) :: test_real32

            call set_ieee_positive_inf(test_real32)

            if ( ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_positive_inf(test_real32) must be .false.'
            end if

        end block


        block

            real(real32) :: test_real32

            call set_ieee_quiet_nan(test_real32)

            if ( ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_quiet_nan(test_real32) must be .false.'
            end if

        end block


        block

            real(real32) :: test_real32

            call set_ieee_signaling_nan(test_real32)

            if ( ieee_is_finite(test_real32) ) then
                error stop '; NG; result of set_ieee_signaling_nan(test_real32) must be .false.'
            end if

        end block


    end subroutine test_ieee_is_finite_real32

    subroutine test_ieee_is_finite_real64()


        block

            real(real64) :: test_real64

            call set_ieee_negative_inf(test_real64)

            if ( ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_negative_inf(test_real64) must be .false.'
            end if

        end block


        block

            real(real64) :: test_real64

            call set_ieee_negative_zero(test_real64)

            if ( .not. ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_negative_zero(test_real64) must be .true.'
            end if

        end block


        block

            real(real64) :: test_real64

            call set_ieee_positive_zero(test_real64)

            if ( .not. ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_positive_zero(test_real64) must be .true.'
            end if

        end block


        block

            real(real64) :: test_real64

            call set_ieee_positive_inf(test_real64)

            if ( ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_positive_inf(test_real64) must be .false.'
            end if

        end block


        block

            real(real64) :: test_real64

            call set_ieee_quiet_nan(test_real64)

            if ( ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_quiet_nan(test_real64) must be .false.'
            end if

        end block


        block

            real(real64) :: test_real64

            call set_ieee_signaling_nan(test_real64)

            if ( ieee_is_finite(test_real64) ) then
                error stop '; NG; result of set_ieee_signaling_nan(test_real64) must be .false.'
            end if

        end block


    end subroutine test_ieee_is_finite_real64

    subroutine test_ieee_is_finite_real128()


        block

            real(real128) :: test_real128

            call set_ieee_negative_inf(test_real128)

            if ( ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_negative_inf(test_real128) must be .false.'
            end if

        end block


        block

            real(real128) :: test_real128

            call set_ieee_negative_zero(test_real128)

            if ( .not. ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_negative_zero(test_real128) must be .true.'
            end if

        end block


        block

            real(real128) :: test_real128

            call set_ieee_positive_zero(test_real128)

            if ( .not. ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_positive_zero(test_real128) must be .true.'
            end if

        end block


        block

            real(real128) :: test_real128

            call set_ieee_positive_inf(test_real128)

            if ( ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_positive_inf(test_real128) must be .false.'
            end if

        end block


        block

            real(real128) :: test_real128

            call set_ieee_quiet_nan(test_real128)

            if ( ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_quiet_nan(test_real128) must be .false.'
            end if

        end block


        block

            real(real128) :: test_real128

            call set_ieee_signaling_nan(test_real128)

            if ( ieee_is_finite(test_real128) ) then
                error stop '; NG; result of set_ieee_signaling_nan(test_real128) must be .false.'
            end if

        end block


    end subroutine test_ieee_is_finite_real128

end submodule imp_test_ieee_is_finite
