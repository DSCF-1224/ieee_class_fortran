module ieee_class_fortran_test

    use,     intrinsic :: iso_fortran_env, only: real32
    use,     intrinsic :: iso_fortran_env, only: real64
    use,     intrinsic :: iso_fortran_env, only: real128
    use, non_intrinsic :: ieee_class_fortran


    implicit none


    private
    public  :: test_ieee_is_finite
    public  :: test_ieee_is_nan
    public  :: test_ieee_is_negative
    public  :: test_is_ieee_negative_inf
    public  :: test_is_ieee_negative_zero
    public  :: test_is_ieee_either_zero
    public  :: test_is_ieee_positive_zero
    public  :: test_is_ieee_positive_inf
    public  :: test_is_ieee_quiet_nan
    public  :: test_is_ieee_signaling_nan
    public  :: test_set_ieee_negative_inf
    public  :: test_set_ieee_negative_zero
    public  :: test_set_ieee_positive_zero
    public  :: test_set_ieee_positive_inf
    public  :: test_set_ieee_quiet_nan
    public  :: test_set_ieee_signaling_nan
    public  :: test_preconditions


    interface

        module subroutine test_ieee_is_finite
        end subroutine test_ieee_is_finite

        module subroutine test_ieee_is_nan
        end subroutine test_ieee_is_nan

        module subroutine test_ieee_is_negative
        end subroutine test_ieee_is_negative

        module subroutine test_is_ieee_negative_inf
        end subroutine test_is_ieee_negative_inf

        module subroutine test_is_ieee_negative_zero
        end subroutine test_is_ieee_negative_zero

        module subroutine test_is_ieee_either_zero
        end subroutine test_is_ieee_either_zero

        module subroutine test_is_ieee_positive_zero
        end subroutine test_is_ieee_positive_zero

        module subroutine test_is_ieee_positive_inf
        end subroutine test_is_ieee_positive_inf

        module subroutine test_is_ieee_quiet_nan
        end subroutine test_is_ieee_quiet_nan

        module subroutine test_is_ieee_signaling_nan
        end subroutine test_is_ieee_signaling_nan

        module subroutine test_set_ieee_negative_inf
        end subroutine test_set_ieee_negative_inf

        module subroutine test_set_ieee_negative_zero
        end subroutine test_set_ieee_negative_zero

        module subroutine test_set_ieee_positive_zero
        end subroutine test_set_ieee_positive_zero

        module subroutine test_set_ieee_positive_inf
        end subroutine test_set_ieee_positive_inf

        module subroutine test_set_ieee_quiet_nan
        end subroutine test_set_ieee_quiet_nan

        module subroutine test_set_ieee_signaling_nan
        end subroutine test_set_ieee_signaling_nan

        module subroutine test_preconditions
        end subroutine test_preconditions

    end interface

end module ieee_class_fortran_test
