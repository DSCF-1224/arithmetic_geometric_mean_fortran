program check_invalid_flag
    !! Check that `IEEE_INVALID` is raised
    !! if and only if NaN arises from values that are not NaN:
    !!
    !! - the computation raises it if the inputs are not NaN but the result is NaN,
    !! - `max` and `min` never raise it, because they only read the result, and
    !! - `gap` raises it if it subtracts infinity from infinity.

    use, intrinsic :: iso_fortran_env, only: real32
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: iso_fortran_env, only: real128

    use, intrinsic :: ieee_arithmetic, only: ieee_get_flag
    use, intrinsic :: ieee_arithmetic, only: ieee_invalid
    use, intrinsic :: ieee_arithmetic, only: ieee_set_flag

    use, non_intrinsic :: arithmetic_geometric_mean_fortran

    use, non_intrinsic :: ieee_class_fortran



    implicit none



    call test_real32
    call test_real64
    call test_real128



    contains



    subroutine check_pair_real32(x, y, compute_raises, gap_raises)

        real(real32), intent(in) :: x, y

        logical, intent(in) :: compute_raises
        !! whether the computation must raise `IEEE_INVALID`

        logical, intent(in) :: gap_raises
        !! whether `gap` must raise `IEEE_INVALID`



        call check_pair_half_real32(x, y, compute_raises, gap_raises)
        call check_pair_half_real32(y, x, compute_raises, gap_raises)

    end subroutine check_pair_real32



    subroutine check_pair_real64(x, y, compute_raises, gap_raises)

        real(real64), intent(in) :: x, y

        logical, intent(in) :: compute_raises
        !! whether the computation must raise `IEEE_INVALID`

        logical, intent(in) :: gap_raises
        !! whether `gap` must raise `IEEE_INVALID`



        call check_pair_half_real64(x, y, compute_raises, gap_raises)
        call check_pair_half_real64(y, x, compute_raises, gap_raises)

    end subroutine check_pair_real64



    subroutine check_pair_real128(x, y, compute_raises, gap_raises)

        real(real128), intent(in) :: x, y

        logical, intent(in) :: compute_raises
        !! whether the computation must raise `IEEE_INVALID`

        logical, intent(in) :: gap_raises
        !! whether `gap` must raise `IEEE_INVALID`



        call check_pair_half_real128(x, y, compute_raises, gap_raises)
        call check_pair_half_real128(y, x, compute_raises, gap_raises)

    end subroutine check_pair_real128



    subroutine check_pair_half_real32(x, y, compute_raises, gap_raises)

        real(real32), intent(in) :: x, y

        logical, intent(in) :: compute_raises, gap_raises



        real(real32), volatile :: val
        !! `volatile` keeps the compiler from removing the function references

        logical :: flag

        type(arithmetic_geometric_mean_real32_type) :: list



        call ieee_set_flag(ieee_invalid, .false.)

        val = arithmetic_geometric_mean(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        call list%compute(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop




        call ieee_set_flag(ieee_invalid, .false.)

        val = max(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = min(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = gap(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. gap_raises) error stop

    end subroutine check_pair_half_real32



    subroutine check_pair_half_real64(x, y, compute_raises, gap_raises)

        real(real64), intent(in) :: x, y

        logical, intent(in) :: compute_raises, gap_raises



        real(real64), volatile :: val
        !! `volatile` keeps the compiler from removing the function references

        logical :: flag

        type(arithmetic_geometric_mean_real64_type) :: list



        call ieee_set_flag(ieee_invalid, .false.)

        val = arithmetic_geometric_mean(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        call list%compute(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop




        call ieee_set_flag(ieee_invalid, .false.)

        val = max(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = min(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = gap(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. gap_raises) error stop

    end subroutine check_pair_half_real64



    subroutine check_pair_half_real128(x, y, compute_raises, gap_raises)

        real(real128), intent(in) :: x, y

        logical, intent(in) :: compute_raises, gap_raises



        real(real128), volatile :: val
        !! `volatile` keeps the compiler from removing the function references

        logical :: flag

        type(arithmetic_geometric_mean_real128_type) :: list



        call ieee_set_flag(ieee_invalid, .false.)

        val = arithmetic_geometric_mean(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        call list%compute(x, y)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. compute_raises) error stop




        call ieee_set_flag(ieee_invalid, .false.)

        val = max(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = min(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag) error stop



        call ieee_set_flag(ieee_invalid, .false.)

        val = gap(list)

        call ieee_get_flag(ieee_invalid, flag)

        if (flag .neqv. gap_raises) error stop

    end subroutine check_pair_half_real128



    subroutine test_real32

        real(real32), parameter :: huge_real32 = huge(0.0_real32)
        real(real32), parameter :: tiny_real32 = tiny(0.0_real32)



        real(real32) :: quiet_nan_real32, negative_inf_real32, positive_inf_real32



        call set_ieee_quiet_nan    ( quiet_nan_real32    )
        call set_ieee_negative_inf ( negative_inf_real32 )
        call set_ieee_positive_inf ( positive_inf_real32 )



        ! the result is finite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real32( &!
                x              = 1.0_real32 , &!
                y              = 2.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = 1.0_real32  , &!
                y              = tiny_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = tiny_real32 , &!
                y              = tiny_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = huge_real32 , &!
                y              = huge_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = 0.0_real32 , &!
                y              = 0.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = 0.0_real32 , &!
                y              = 1.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              =  0.0_real32 , &!
                y              = -1.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! the result is infinite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .true.    &!
        )

            call check_pair_real32( &!
                x              = 1.0_real32          , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = positive_inf_real32 , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN is propagated from the inputs
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real32( &!
                x              = quiet_nan_real32 , &!
                y              = 1.0_real32       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = quiet_nan_real32 , &!
                y              = -1.0_real32      , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = quiet_nan_real32 , &!
                y              = 0.0_real32       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = quiet_nan_real32    , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = quiet_nan_real32 , &!
                y              = quiet_nan_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from nonzero inputs, at least one of which is negative
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real32( &!
                x              = -1.0_real32 , &!
                y              =  1.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = -1.0_real32 , &!
                y              = -1.0_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = -1.0_real32         , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = negative_inf_real32 , &!
                y              = 1.0_real32          , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = negative_inf_real32 , &!
                y              = -1.0_real32         , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = negative_inf_real32 , &!
                y              = negative_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from zero paired with infinity
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real32( &!
                x              = 0.0_real32          , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = -0.0_real32         , &!
                y              = positive_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = 0.0_real32          , &!
                y              = negative_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real32( &!
                x              = -0.0_real32         , &!
                y              = negative_inf_real32 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate

    end subroutine test_real32



    subroutine test_real64

        real(real64), parameter :: huge_real64 = huge(0.0_real64)
        real(real64), parameter :: tiny_real64 = tiny(0.0_real64)



        real(real64) :: quiet_nan_real64, negative_inf_real64, positive_inf_real64



        call set_ieee_quiet_nan    ( quiet_nan_real64    )
        call set_ieee_negative_inf ( negative_inf_real64 )
        call set_ieee_positive_inf ( positive_inf_real64 )



        ! the result is finite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real64( &!
                x              = 1.0_real64 , &!
                y              = 2.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = 1.0_real64  , &!
                y              = tiny_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = tiny_real64 , &!
                y              = tiny_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = huge_real64 , &!
                y              = huge_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = 0.0_real64 , &!
                y              = 0.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = 0.0_real64 , &!
                y              = 1.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              =  0.0_real64 , &!
                y              = -1.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! the result is infinite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .true.    &!
        )

            call check_pair_real64( &!
                x              = 1.0_real64          , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = positive_inf_real64 , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN is propagated from the inputs
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real64( &!
                x              = quiet_nan_real64 , &!
                y              = 1.0_real64       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = quiet_nan_real64 , &!
                y              = -1.0_real64      , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = quiet_nan_real64 , &!
                y              = 0.0_real64       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = quiet_nan_real64    , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = quiet_nan_real64 , &!
                y              = quiet_nan_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from nonzero inputs, at least one of which is negative
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real64( &!
                x              = -1.0_real64 , &!
                y              =  1.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = -1.0_real64 , &!
                y              = -1.0_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = -1.0_real64         , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = negative_inf_real64 , &!
                y              = 1.0_real64          , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = negative_inf_real64 , &!
                y              = -1.0_real64         , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = negative_inf_real64 , &!
                y              = negative_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from zero paired with infinity
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real64( &!
                x              = 0.0_real64          , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = -0.0_real64         , &!
                y              = positive_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = 0.0_real64          , &!
                y              = negative_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real64( &!
                x              = -0.0_real64         , &!
                y              = negative_inf_real64 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate

    end subroutine test_real64



    subroutine test_real128

        real(real128), parameter :: huge_real128 = huge(0.0_real128)
        real(real128), parameter :: tiny_real128 = tiny(0.0_real128)



        real(real128) :: quiet_nan_real128, negative_inf_real128, positive_inf_real128



        call set_ieee_quiet_nan    ( quiet_nan_real128    )
        call set_ieee_negative_inf ( negative_inf_real128 )
        call set_ieee_positive_inf ( positive_inf_real128 )



        ! the result is finite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real128( &!
                x              = 1.0_real128 , &!
                y              = 2.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = 1.0_real128  , &!
                y              = tiny_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = tiny_real128 , &!
                y              = tiny_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = huge_real128 , &!
                y              = huge_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = 0.0_real128 , &!
                y              = 0.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = 0.0_real128 , &!
                y              = 1.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              =  0.0_real128 , &!
                y              = -1.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! the result is infinite
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .true.    &!
        )

            call check_pair_real128( &!
                x              = 1.0_real128          , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = positive_inf_real128 , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN is propagated from the inputs
        associate( &!
            expected_compute_raises => .false. , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real128( &!
                x              = quiet_nan_real128 , &!
                y              = 1.0_real128       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = quiet_nan_real128 , &!
                y              = -1.0_real128      , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = quiet_nan_real128 , &!
                y              = 0.0_real128       , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = quiet_nan_real128    , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = quiet_nan_real128 , &!
                y              = quiet_nan_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from nonzero inputs, at least one of which is negative
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real128( &!
                x              = -1.0_real128 , &!
                y              =  1.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = -1.0_real128 , &!
                y              = -1.0_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = -1.0_real128         , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = negative_inf_real128 , &!
                y              = 1.0_real128          , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = negative_inf_real128 , &!
                y              = -1.0_real128         , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = negative_inf_real128 , &!
                y              = negative_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate



        ! NaN arises from zero paired with infinity
        associate( &!
            expected_compute_raises => .true.  , &!
            expected_gap_raises     => .false.   &!
        )

            call check_pair_real128( &!
                x              = 0.0_real128          , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = -0.0_real128         , &!
                y              = positive_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = 0.0_real128          , &!
                y              = negative_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

            call check_pair_real128( &!
                x              = -0.0_real128         , &!
                y              = negative_inf_real128 , &!
                compute_raises = expected_compute_raises , &!
                gap_raises     = expected_gap_raises       &!
            )

        end associate

    end subroutine test_real128

end program check_invalid_flag
