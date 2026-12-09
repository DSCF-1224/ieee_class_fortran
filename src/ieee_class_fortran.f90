module ieee_class_fortran
    !! @note
    !! - This module supports `real128`
    !! - Whether `real128` is available depends on the compiler and the platform
    !! @endnote


    use, intrinsic :: iso_fortran_env, only: real32
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: iso_fortran_env, only: real128


    use, intrinsic :: ieee_arithmetic, only: operator(.eq.)
    use, intrinsic :: ieee_arithmetic, only: ieee_class
    use, intrinsic :: ieee_arithmetic, only: ieee_class_type
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_inf
    use, intrinsic :: ieee_arithmetic, only: ieee_negative_zero
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_zero
    use, intrinsic :: ieee_arithmetic, only: ieee_positive_inf
    use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan
    use, intrinsic :: ieee_arithmetic, only: ieee_signaling_nan
    use, intrinsic :: ieee_arithmetic, only: ieee_value


    implicit none


    private
    public  :: is_ieee_negative_inf
    public  :: is_ieee_negative_zero
    public  :: is_ieee_either_zero
    public  :: is_ieee_positive_zero
    public  :: is_ieee_positive_inf
    public  :: is_ieee_quiet_nan
    public  :: is_ieee_signaling_nan
    public  :: set_ieee_negative_inf
    public  :: set_ieee_negative_zero
    public  :: set_ieee_positive_zero
    public  :: set_ieee_positive_inf
    public  :: set_ieee_quiet_nan
    public  :: set_ieee_signaling_nan


    !> Checks whether `x` is `ieee_negative_inf`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_negative_inf
        module procedure :: is_ieee_negative_inf_class
        module procedure :: is_ieee_negative_inf_real32
        module procedure :: is_ieee_negative_inf_real64
        module procedure :: is_ieee_negative_inf_real128
    end interface


    !> Checks whether `x` is `ieee_negative_zero`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_negative_zero
        module procedure :: is_ieee_negative_zero_class
        module procedure :: is_ieee_negative_zero_real32
        module procedure :: is_ieee_negative_zero_real64
        module procedure :: is_ieee_negative_zero_real128
    end interface


    !> Checks whether `x` is either `ieee_negative_zero` or `ieee_positive_zero`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_either_zero
        module procedure :: is_ieee_either_zero_class
        module procedure :: is_ieee_either_zero_real32
        module procedure :: is_ieee_either_zero_real64
        module procedure :: is_ieee_either_zero_real128
    end interface


    !> Checks whether `x` is `ieee_positive_zero`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_positive_zero
        module procedure :: is_ieee_positive_zero_class
        module procedure :: is_ieee_positive_zero_real32
        module procedure :: is_ieee_positive_zero_real64
        module procedure :: is_ieee_positive_zero_real128
    end interface


    !> Checks whether `x` is `ieee_positive_inf`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_positive_inf
        module procedure :: is_ieee_positive_inf_class
        module procedure :: is_ieee_positive_inf_real32
        module procedure :: is_ieee_positive_inf_real64
        module procedure :: is_ieee_positive_inf_real128
    end interface


    !> Checks whether `x` is `ieee_quiet_nan`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_quiet_nan
        module procedure :: is_ieee_quiet_nan_class
        module procedure :: is_ieee_quiet_nan_real32
        module procedure :: is_ieee_quiet_nan_real64
        module procedure :: is_ieee_quiet_nan_real128
    end interface


    !> Checks whether `x` is `ieee_signaling_nan`;
    !> for a real `x`, `ieee_class(x)` is checked
    interface is_ieee_signaling_nan
        module procedure :: is_ieee_signaling_nan_class
        module procedure :: is_ieee_signaling_nan_real32
        module procedure :: is_ieee_signaling_nan_real64
        module procedure :: is_ieee_signaling_nan_real128
    end interface


    !> Assigns `ieee_value(x, ieee_negative_inf)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_negative_inf
        module procedure :: set_ieee_negative_inf_real32
        module procedure :: set_ieee_negative_inf_real64
        module procedure :: set_ieee_negative_inf_real128
        module procedure :: set_ieee_negative_inf_complex_real32
        module procedure :: set_ieee_negative_inf_complex_real64
        module procedure :: set_ieee_negative_inf_complex_real128
    end interface


    !> Assigns `ieee_value(x, ieee_negative_zero)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_negative_zero
        module procedure :: set_ieee_negative_zero_real32
        module procedure :: set_ieee_negative_zero_real64
        module procedure :: set_ieee_negative_zero_real128
        module procedure :: set_ieee_negative_zero_complex_real32
        module procedure :: set_ieee_negative_zero_complex_real64
        module procedure :: set_ieee_negative_zero_complex_real128
    end interface


    !> Assigns `ieee_value(x, ieee_positive_zero)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_positive_zero
        module procedure :: set_ieee_positive_zero_real32
        module procedure :: set_ieee_positive_zero_real64
        module procedure :: set_ieee_positive_zero_real128
        module procedure :: set_ieee_positive_zero_complex_real32
        module procedure :: set_ieee_positive_zero_complex_real64
        module procedure :: set_ieee_positive_zero_complex_real128
    end interface


    !> Assigns `ieee_value(x, ieee_positive_inf)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_positive_inf
        module procedure :: set_ieee_positive_inf_real32
        module procedure :: set_ieee_positive_inf_real64
        module procedure :: set_ieee_positive_inf_real128
        module procedure :: set_ieee_positive_inf_complex_real32
        module procedure :: set_ieee_positive_inf_complex_real64
        module procedure :: set_ieee_positive_inf_complex_real128
    end interface


    !> Assigns `ieee_value(x, ieee_quiet_nan)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_quiet_nan
        module procedure :: set_ieee_quiet_nan_real32
        module procedure :: set_ieee_quiet_nan_real64
        module procedure :: set_ieee_quiet_nan_real128
        module procedure :: set_ieee_quiet_nan_complex_real32
        module procedure :: set_ieee_quiet_nan_complex_real64
        module procedure :: set_ieee_quiet_nan_complex_real128
    end interface


    !> Assigns `ieee_value(x, ieee_signaling_nan)` to `x`;
    !> for a complex `x`, does so for each of `x%re` and `x%im`
    interface set_ieee_signaling_nan
        module procedure :: set_ieee_signaling_nan_real32
        module procedure :: set_ieee_signaling_nan_real64
        module procedure :: set_ieee_signaling_nan_real128
        module procedure :: set_ieee_signaling_nan_complex_real32
        module procedure :: set_ieee_signaling_nan_complex_real64
        module procedure :: set_ieee_signaling_nan_complex_real128
    end interface


    contains


    !> Checks whether `x` is `ieee_negative_inf`
    logical elemental function is_ieee_negative_inf_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_negative_inf

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_inf`
    logical elemental function is_ieee_negative_inf_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_negative_inf( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_inf`
    logical elemental function is_ieee_negative_inf_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_negative_inf( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_inf`
    logical elemental function is_ieee_negative_inf_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_negative_inf( ieee_class(x) )

    end function




    !> Checks whether `x` is `ieee_negative_zero`
    logical elemental function is_ieee_negative_zero_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_negative_zero

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_zero`
    logical elemental function is_ieee_negative_zero_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_negative_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_zero`
    logical elemental function is_ieee_negative_zero_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_negative_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_negative_zero`
    logical elemental function is_ieee_negative_zero_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_negative_zero( ieee_class(x) )

    end function




    !> Checks whether `x` is either `ieee_negative_zero` or `ieee_positive_zero`
    logical elemental function is_ieee_either_zero_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status =      is_ieee_negative_zero(x) &!
        &        .or. is_ieee_positive_zero(x)

    end function


    !> Checks whether `ieee_class(x)` is either `ieee_negative_zero` or `ieee_positive_zero`
    logical elemental function is_ieee_either_zero_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_either_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is either `ieee_negative_zero` or `ieee_positive_zero`
    logical elemental function is_ieee_either_zero_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_either_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is either `ieee_negative_zero` or `ieee_positive_zero`
    logical elemental function is_ieee_either_zero_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_either_zero( ieee_class(x) )

    end function




    !> Checks whether `x` is `ieee_positive_zero`
    logical elemental function is_ieee_positive_zero_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_positive_zero

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_zero`
    logical elemental function is_ieee_positive_zero_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_positive_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_zero`
    logical elemental function is_ieee_positive_zero_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_positive_zero( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_zero`
    logical elemental function is_ieee_positive_zero_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_positive_zero( ieee_class(x) )

    end function




    !> Checks whether `x` is `ieee_positive_inf`
    logical elemental function is_ieee_positive_inf_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_positive_inf

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_inf`
    logical elemental function is_ieee_positive_inf_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_positive_inf( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_inf`
    logical elemental function is_ieee_positive_inf_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_positive_inf( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_positive_inf`
    logical elemental function is_ieee_positive_inf_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_positive_inf( ieee_class(x) )

    end function




    !> Checks whether `x` is `ieee_quiet_nan`
    logical elemental function is_ieee_quiet_nan_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_quiet_nan

    end function


    !> Checks whether `ieee_class(x)` is `ieee_quiet_nan`
    logical elemental function is_ieee_quiet_nan_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_quiet_nan( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_quiet_nan`
    logical elemental function is_ieee_quiet_nan_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_quiet_nan( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_quiet_nan`
    logical elemental function is_ieee_quiet_nan_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_quiet_nan( ieee_class(x) )

    end function




    !> Checks whether `x` is `ieee_signaling_nan`
    logical elemental function is_ieee_signaling_nan_class(x) result(status)

        type(ieee_class_type), intent(in) :: x

        status = x .eq. ieee_signaling_nan

    end function


    !> Checks whether `ieee_class(x)` is `ieee_signaling_nan`
    logical elemental function is_ieee_signaling_nan_real32(x) result(status)

        real(real32), intent(in) :: x

        status = is_ieee_signaling_nan( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_signaling_nan`
    logical elemental function is_ieee_signaling_nan_real64(x) result(status)

        real(real64), intent(in) :: x

        status = is_ieee_signaling_nan( ieee_class(x) )

    end function


    !> Checks whether `ieee_class(x)` is `ieee_signaling_nan`
    logical elemental function is_ieee_signaling_nan_real128(x) result(status)

        real(real128), intent(in) :: x

        status = is_ieee_signaling_nan( ieee_class(x) )

    end function




    !> Assigns `ieee_value(x, ieee_negative_inf)` to `x`
    elemental subroutine set_ieee_negative_inf_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_inf )

    end subroutine


    !> Assigns `ieee_value(x, ieee_negative_inf)` to `x`
    elemental subroutine set_ieee_negative_inf_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_inf )

    end subroutine


    !> Assigns `ieee_value(x, ieee_negative_inf)` to `x`
    elemental subroutine set_ieee_negative_inf_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_inf )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_negative_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_inf)` to `x%im`
    elemental subroutine set_ieee_negative_inf_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_negative_inf(x%re)
        call set_ieee_negative_inf(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_negative_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_inf)` to `x%im`
    elemental subroutine set_ieee_negative_inf_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_negative_inf(x%re)
        call set_ieee_negative_inf(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_negative_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_inf)` to `x%im`
    elemental subroutine set_ieee_negative_inf_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_negative_inf(x%re)
        call set_ieee_negative_inf(x%im)

    end subroutine




    !> Assigns `ieee_value(x, ieee_negative_zero)` to `x`
    elemental subroutine set_ieee_negative_zero_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_zero )

    end subroutine


    !> Assigns `ieee_value(x, ieee_negative_zero)` to `x`
    elemental subroutine set_ieee_negative_zero_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_zero )

    end subroutine


    !> Assigns `ieee_value(x, ieee_negative_zero)` to `x`
    elemental subroutine set_ieee_negative_zero_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_negative_zero )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_negative_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_zero)` to `x%im`
    elemental subroutine set_ieee_negative_zero_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_negative_zero(x%re)
        call set_ieee_negative_zero(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_negative_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_zero)` to `x%im`
    elemental subroutine set_ieee_negative_zero_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_negative_zero(x%re)
        call set_ieee_negative_zero(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_negative_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_negative_zero)` to `x%im`
    elemental subroutine set_ieee_negative_zero_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_negative_zero(x%re)
        call set_ieee_negative_zero(x%im)

    end subroutine




    !> Assigns `ieee_value(x, ieee_positive_zero)` to `x`
    elemental subroutine set_ieee_positive_zero_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_zero )

    end subroutine


    !> Assigns `ieee_value(x, ieee_positive_zero)` to `x`
    elemental subroutine set_ieee_positive_zero_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_zero )

    end subroutine


    !> Assigns `ieee_value(x, ieee_positive_zero)` to `x`
    elemental subroutine set_ieee_positive_zero_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_zero )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_positive_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_zero)` to `x%im`
    elemental subroutine set_ieee_positive_zero_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_positive_zero(x%re)
        call set_ieee_positive_zero(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_positive_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_zero)` to `x%im`
    elemental subroutine set_ieee_positive_zero_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_positive_zero(x%re)
        call set_ieee_positive_zero(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_positive_zero)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_zero)` to `x%im`
    elemental subroutine set_ieee_positive_zero_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_positive_zero(x%re)
        call set_ieee_positive_zero(x%im)

    end subroutine




    !> Assigns `ieee_value(x, ieee_positive_inf)` to `x`
    elemental subroutine set_ieee_positive_inf_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_inf )

    end subroutine


    !> Assigns `ieee_value(x, ieee_positive_inf)` to `x`
    elemental subroutine set_ieee_positive_inf_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_inf )

    end subroutine


    !> Assigns `ieee_value(x, ieee_positive_inf)` to `x`
    elemental subroutine set_ieee_positive_inf_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_positive_inf )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_positive_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_inf)` to `x%im`
    elemental subroutine set_ieee_positive_inf_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_positive_inf(x%re)
        call set_ieee_positive_inf(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_positive_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_inf)` to `x%im`
    elemental subroutine set_ieee_positive_inf_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_positive_inf(x%re)
        call set_ieee_positive_inf(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_positive_inf)` to `x%re`
    !> and `ieee_value(x%im, ieee_positive_inf)` to `x%im`
    elemental subroutine set_ieee_positive_inf_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_positive_inf(x%re)
        call set_ieee_positive_inf(x%im)

    end subroutine




    !> Assigns `ieee_value(x, ieee_quiet_nan)` to `x`
    elemental subroutine set_ieee_quiet_nan_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_quiet_nan )

    end subroutine


    !> Assigns `ieee_value(x, ieee_quiet_nan)` to `x`
    elemental subroutine set_ieee_quiet_nan_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_quiet_nan )

    end subroutine


    !> Assigns `ieee_value(x, ieee_quiet_nan)` to `x`
    elemental subroutine set_ieee_quiet_nan_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_quiet_nan )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_quiet_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_quiet_nan)` to `x%im`
    elemental subroutine set_ieee_quiet_nan_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_quiet_nan(x%re)
        call set_ieee_quiet_nan(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_quiet_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_quiet_nan)` to `x%im`
    elemental subroutine set_ieee_quiet_nan_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_quiet_nan(x%re)
        call set_ieee_quiet_nan(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_quiet_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_quiet_nan)` to `x%im`
    elemental subroutine set_ieee_quiet_nan_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_quiet_nan(x%re)
        call set_ieee_quiet_nan(x%im)

    end subroutine




    !> Assigns `ieee_value(x, ieee_signaling_nan)` to `x`
    elemental subroutine set_ieee_signaling_nan_real32(x)

        real(real32), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_signaling_nan )

    end subroutine


    !> Assigns `ieee_value(x, ieee_signaling_nan)` to `x`
    elemental subroutine set_ieee_signaling_nan_real64(x)

        real(real64), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_signaling_nan )

    end subroutine


    !> Assigns `ieee_value(x, ieee_signaling_nan)` to `x`
    elemental subroutine set_ieee_signaling_nan_real128(x)

        real(real128), intent(inout) :: x

        x = ieee_value( x = x, class = ieee_signaling_nan )

    end subroutine



    !> Assigns `ieee_value(x%re, ieee_signaling_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_signaling_nan)` to `x%im`
    elemental subroutine set_ieee_signaling_nan_complex_real32(x)

        complex(real32), intent(inout) :: x

        call set_ieee_signaling_nan(x%re)
        call set_ieee_signaling_nan(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_signaling_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_signaling_nan)` to `x%im`
    elemental subroutine set_ieee_signaling_nan_complex_real64(x)

        complex(real64), intent(inout) :: x

        call set_ieee_signaling_nan(x%re)
        call set_ieee_signaling_nan(x%im)

    end subroutine


    !> Assigns `ieee_value(x%re, ieee_signaling_nan)` to `x%re`
    !> and `ieee_value(x%im, ieee_signaling_nan)` to `x%im`
    elemental subroutine set_ieee_signaling_nan_complex_real128(x)

        complex(real128), intent(inout) :: x

        call set_ieee_signaling_nan(x%re)
        call set_ieee_signaling_nan(x%im)

    end subroutine


end module ieee_class_fortran
