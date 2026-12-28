program check_scaling
    !! Check that scaling both inputs by a power of two scales the results exactly:
    !! AGM(2**k * a, 2**k * b) == 2**k * AGM(a, b).
    !!
    !! The pairs are `a = 1` and `b = s * 2**j`, where
    !!
    !! - the significand `s` is the smallest, the next to the smallest,
    !!   the middle and the largest value in [1, 2), and
    !! - the ratio exponent `j` is 0, plus or minus every power of two below
    !!   the width of the exponent range, and plus or minus that width.
    !!
    !! Within the normal range, every floating-point operation of the iteration
    !! scales exactly by a power of two.
    !! So, among the values of the exponent `k` that keep both inputs normal,
    !! the checked ones are those where a value in the iteration can be near
    !! the limits of the normal range:
    !!
    !! - the product of two iterates is near `tiny` or `huge`,
    !! - the sum of two iterates is near `huge`, or
    !! - the ulp of the smaller input is subnormal.
    !!
    !! Then, for every kind, `x + y` overflows for some of the checked pairs,
    !! and `x * y` overflows for some and underflows below `tiny` for others.
    !! The test checks this as well.
    !! This selection follows the operations of the current iteration:
    !! review it when they change.

    use, intrinsic :: iso_fortran_env, only: real32
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: iso_fortran_env, only: real128

    use, intrinsic :: ieee_arithmetic, only: ieee_is_normal
    use, intrinsic :: ieee_arithmetic, only: ieee_scalb

    use, non_intrinsic :: arithmetic_geometric_mean_fortran

    use, non_intrinsic :: ieee_class_fortran



    implicit none



    integer, parameter :: maxexponent_real32 = maxexponent(0.0_real32)
    integer, parameter :: maxexponent_real64 = maxexponent(0.0_real64)
    integer, parameter :: maxexponent_real128 = maxexponent(0.0_real128)

    integer, parameter :: minexponent_real32 = minexponent(0.0_real32)
    integer, parameter :: minexponent_real64 = minexponent(0.0_real64)
    integer, parameter :: minexponent_real128 = minexponent(0.0_real128)

    ! the indices of `found`:
    ! whether some checked pair makes `x + y` overflow,
    ! `x * y` overflow, or `x * y` fall below `tiny`

    integer, parameter :: index_found_sum_overflow      = 1
    integer, parameter :: index_found_product_overflow  = 2
    integer, parameter :: index_found_product_underflow = 3

    integer, parameter :: maxval_index_found = &!
        max( &!
            index_found_sum_overflow      , &!
            index_found_product_overflow  , &!
            index_found_product_underflow   &!
        )



    call test_real32
    call test_real64
    call test_real128



    contains



    elemental function is_near_limits_real32(x, y) result(stat)
        !! Whether a value in the iteration from `x` and `y` can be near
        !! the limits of the normal range.
        !!
        !! @note
        !! With `exponent`, `tiny` has the exponent `minexponent`,
        !! a value just below `tiny` has `minexponent - 1`,
        !! `huge` has `maxexponent`,
        !! and a value beyond `huge` has `maxexponent + 1`.
        !! @endnote

        real(real32), intent(in) :: x, y

        logical :: stat

        integer, parameter :: margin = 2
        !! absorbs the rounding of the iterates,
        !! and includes one value of `k` beyond each limit



        associate( &!
            exponent_lower  => exponent( min(x, y) ) , &!
            exponent_higher => exponent( max(x, y) )   &!
        )

            ! the ulp of the smaller input is subnormal
            stat = (exponent_lower - digits(x)) .lt. (minexponent_real32 + margin)

            ! the sum of two iterates, at most `2 * max(x, y)`, is near `huge`
            stat = stat .or. ( exponent_higher .ge. (maxexponent_real32 - margin) )


            ! the product of two iterates, whose exponent lies in
            ! [exponent_lower + exponent_higher - 1, 2 * exponent_higher],
            ! is near `tiny` or `huge`

            associate( &!
                lower_1 => exponent_lower  + exponent_higher - 1 , &!
                upper_1 => exponent_higher + exponent_higher       &!
            )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = minexponent_real32 - margin - 1 , &!
                    upper_2 = minexponent_real32 + margin       &!
                )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = maxexponent_real32 - margin     , &!
                    upper_2 = maxexponent_real32 + margin + 1   &!
                )

            end associate

        end associate

    end function is_near_limits_real32



    elemental function is_near_limits_real64(x, y) result(stat)
        !! Whether a value in the iteration from `x` and `y` can be near
        !! the limits of the normal range.
        !!
        !! @note
        !! With `exponent`, `tiny` has the exponent `minexponent`,
        !! a value just below `tiny` has `minexponent - 1`,
        !! `huge` has `maxexponent`,
        !! and a value beyond `huge` has `maxexponent + 1`.
        !! @endnote

        real(real64), intent(in) :: x, y

        logical :: stat

        integer, parameter :: margin = 2
        !! absorbs the rounding of the iterates,
        !! and includes one value of `k` beyond each limit



        associate( &!
            exponent_lower  => exponent( min(x, y) ) , &!
            exponent_higher => exponent( max(x, y) )   &!
        )

            ! the ulp of the smaller input is subnormal
            stat = (exponent_lower - digits(x)) .lt. (minexponent_real64 + margin)

            ! the sum of two iterates, at most `2 * max(x, y)`, is near `huge`
            stat = stat .or. ( exponent_higher .ge. (maxexponent_real64 - margin) )


            ! the product of two iterates, whose exponent lies in
            ! [exponent_lower + exponent_higher - 1, 2 * exponent_higher],
            ! is near `tiny` or `huge`

            associate( &!
                lower_1 => exponent_lower  + exponent_higher - 1 , &!
                upper_1 => exponent_higher + exponent_higher       &!
            )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = minexponent_real64 - margin - 1 , &!
                    upper_2 = minexponent_real64 + margin       &!
                )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = maxexponent_real64 - margin     , &!
                    upper_2 = maxexponent_real64 + margin + 1   &!
                )

            end associate

        end associate

    end function is_near_limits_real64



    elemental function is_near_limits_real128(x, y) result(stat)
        !! Whether a value in the iteration from `x` and `y` can be near
        !! the limits of the normal range.
        !!
        !! @note
        !! With `exponent`, `tiny` has the exponent `minexponent`,
        !! a value just below `tiny` has `minexponent - 1`,
        !! `huge` has `maxexponent`,
        !! and a value beyond `huge` has `maxexponent + 1`.
        !! @endnote

        real(real128), intent(in) :: x, y

        logical :: stat

        integer, parameter :: margin = 2
        !! absorbs the rounding of the iterates,
        !! and includes one value of `k` beyond each limit



        associate( &!
            exponent_lower  => exponent( min(x, y) ) , &!
            exponent_higher => exponent( max(x, y) )   &!
        )

            ! the ulp of the smaller input is subnormal
            stat = (exponent_lower - digits(x)) .lt. (minexponent_real128 + margin)

            ! the sum of two iterates, at most `2 * max(x, y)`, is near `huge`
            stat = stat .or. ( exponent_higher .ge. (maxexponent_real128 - margin) )


            ! the product of two iterates, whose exponent lies in
            ! [exponent_lower + exponent_higher - 1, 2 * exponent_higher],
            ! is near `tiny` or `huge`

            associate( &!
                lower_1 => exponent_lower  + exponent_higher - 1 , &!
                upper_1 => exponent_higher + exponent_higher       &!
            )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = minexponent_real128 - margin - 1 , &!
                    upper_2 = minexponent_real128 + margin       &!
                )

                stat = stat .or. overlaps( &!
                    lower_1 = lower_1 , &!
                    upper_1 = upper_1 , &!
                    lower_2 = maxexponent_real128 - margin     , &!
                    upper_2 = maxexponent_real128 + margin + 1   &!
                )

            end associate

        end associate

    end function is_near_limits_real128



    elemental function overlaps(lower_1, upper_1, lower_2, upper_2) result(stat)
        !! Whether [lower_1, upper_1] and [lower_2, upper_2] overlap.

        integer, intent(in) :: lower_1, upper_1, lower_2, upper_2

        logical :: stat

        stat = (lower_1 .le. upper_2) .and. (lower_2 .le. upper_1)

    end function overlaps



    subroutine check_pair_real32(s, j, found)

        real(real32), intent(in) :: s
        !! the significand of `b`, in [1, 2)

        integer, intent(in) :: j
        !! the exponent of the ratio `b / a`

        logical, intent(inout) :: found(maxval_index_found)
        !! updated with the checked pairs of this `s` and `j`



        real(real32), parameter :: a = 1.0_real32

        integer, parameter :: exponent_a = exponent(a)



        integer :: k

        type(arithmetic_geometric_mean_real32_type) :: list_ref, list



        ! `2**k * a` and `2**(k + j) * s` are normal
        ! if and only if `k` lies in [k_lower, k_upper],
        ! because `a` and `s` share the exponent.
        ! `expected` is the reference result scaled by `2**(k - k_ref)`

        associate( &!
            k_lower => minexponent_real32 - exponent_a - min(0, j) , &!
            k_upper => maxexponent_real32 - exponent_a - max(0, j)   &!
        )

            associate(k_ref => (k_lower + k_upper) / 2)

                call list_ref%compute( &!
                    x = ieee_scalb(a, k_ref    ) , &!
                    y = ieee_scalb(s, k_ref + j)   &!
                )

                do k = k_lower, k_upper

                    associate( &!
                        x => ieee_scalb(a, k    ) , &! 2**k * a
                        y => ieee_scalb(s, k + j)   &! 2**(k + j) * s
                    )

                        if ( .not. ieee_is_normal(x) ) error stop
                        if ( .not. ieee_is_normal(y) ) error stop

                        if ( (k .ne. k_ref) .and. .not. is_near_limits_real32(x, y) ) cycle



                        found(index_found_sum_overflow) = &!
                        found(index_found_sum_overflow) .or. &!
                        is_ieee_positive_inf(x + y)

                        found(index_found_product_overflow) = &!
                        found(index_found_product_overflow) .or. &!
                        is_ieee_positive_inf(x * y)

                        found(index_found_product_underflow) = &!
                        found(index_found_product_underflow) .or. &!
                        ( (x * y) .lt. tiny(x) )



                        associate( &!
                            expected => ieee_scalb(max(list_ref), k - k_ref) , &!
                            agm      => arithmetic_geometric_mean(x, y)        &!
                        )

                            if ( .not. is_ieee_positive_zero(agm - expected) ) then
                                error stop
                            end if

                        end associate



                        call list%compute(x, y)

                        associate(expected => ieee_scalb(max(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        associate(expected => ieee_scalb(min(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                    end associate

                end do

            end associate

        end associate

    end subroutine check_pair_real32



    subroutine check_pair_real64(s, j, found)

        real(real64), intent(in) :: s
        !! the significand of `b`, in [1, 2)

        integer, intent(in) :: j
        !! the exponent of the ratio `b / a`

        logical, intent(inout) :: found(maxval_index_found)
        !! updated with the checked pairs of this `s` and `j`



        real(real64), parameter :: a = 1.0_real64

        integer, parameter :: exponent_a = exponent(a)



        integer :: k

        type(arithmetic_geometric_mean_real64_type) :: list_ref, list



        ! `2**k * a` and `2**(k + j) * s` are normal
        ! if and only if `k` lies in [k_lower, k_upper],
        ! because `a` and `s` share the exponent.
        ! `expected` is the reference result scaled by `2**(k - k_ref)`

        associate( &!
            k_lower => minexponent_real64 - exponent_a - min(0, j) , &!
            k_upper => maxexponent_real64 - exponent_a - max(0, j)   &!
        )

            associate(k_ref => (k_lower + k_upper) / 2)

                call list_ref%compute( &!
                    x = ieee_scalb(a, k_ref    ) , &!
                    y = ieee_scalb(s, k_ref + j)   &!
                )

                do k = k_lower, k_upper

                    associate( &!
                        x => ieee_scalb(a, k    ) , &! 2**k * a
                        y => ieee_scalb(s, k + j)   &! 2**(k + j) * s
                    )

                        if ( .not. ieee_is_normal(x) ) error stop
                        if ( .not. ieee_is_normal(y) ) error stop

                        if ( (k .ne. k_ref) .and. .not. is_near_limits_real64(x, y) ) cycle



                        found(index_found_sum_overflow) = &!
                        found(index_found_sum_overflow) .or. &!
                        is_ieee_positive_inf(x + y)

                        found(index_found_product_overflow) = &!
                        found(index_found_product_overflow) .or. &!
                        is_ieee_positive_inf(x * y)

                        found(index_found_product_underflow) = &!
                        found(index_found_product_underflow) .or. &!
                        ( (x * y) .lt. tiny(x) )



                        associate( &!
                            expected => ieee_scalb(max(list_ref), k - k_ref) , &!
                            agm      => arithmetic_geometric_mean(x, y)        &!
                        )

                            if ( .not. is_ieee_positive_zero(agm - expected) ) then
                                error stop
                            end if

                        end associate



                        call list%compute(x, y)

                        associate(expected => ieee_scalb(max(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        associate(expected => ieee_scalb(min(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                    end associate

                end do

            end associate

        end associate

    end subroutine check_pair_real64



    subroutine check_pair_real128(s, j, found)

        real(real128), intent(in) :: s
        !! the significand of `b`, in [1, 2)

        integer, intent(in) :: j
        !! the exponent of the ratio `b / a`

        logical, intent(inout) :: found(maxval_index_found)
        !! updated with the checked pairs of this `s` and `j`



        real(real128), parameter :: a = 1.0_real128

        integer, parameter :: exponent_a = exponent(a)



        integer :: k

        type(arithmetic_geometric_mean_real128_type) :: list_ref, list



        ! `2**k * a` and `2**(k + j) * s` are normal
        ! if and only if `k` lies in [k_lower, k_upper],
        ! because `a` and `s` share the exponent.
        ! `expected` is the reference result scaled by `2**(k - k_ref)`

        associate( &!
            k_lower => minexponent_real128 - exponent_a - min(0, j) , &!
            k_upper => maxexponent_real128 - exponent_a - max(0, j)   &!
        )

            associate(k_ref => (k_lower + k_upper) / 2)

                call list_ref%compute( &!
                    x = ieee_scalb(a, k_ref    ) , &!
                    y = ieee_scalb(s, k_ref + j)   &!
                )

                do k = k_lower, k_upper

                    associate( &!
                        x => ieee_scalb(a, k    ) , &! 2**k * a
                        y => ieee_scalb(s, k + j)   &! 2**(k + j) * s
                    )

                        if ( .not. ieee_is_normal(x) ) error stop
                        if ( .not. ieee_is_normal(y) ) error stop

                        if ( (k .ne. k_ref) .and. .not. is_near_limits_real128(x, y) ) cycle



                        found(index_found_sum_overflow) = &!
                        found(index_found_sum_overflow) .or. &!
                        is_ieee_positive_inf(x + y)

                        found(index_found_product_overflow) = &!
                        found(index_found_product_overflow) .or. &!
                        is_ieee_positive_inf(x * y)

                        found(index_found_product_underflow) = &!
                        found(index_found_product_underflow) .or. &!
                        ( (x * y) .lt. tiny(x) )



                        associate( &!
                            expected => ieee_scalb(max(list_ref), k - k_ref) , &!
                            agm      => arithmetic_geometric_mean(x, y)        &!
                        )

                            if ( .not. is_ieee_positive_zero(agm - expected) ) then
                                error stop
                            end if

                        end associate



                        call list%compute(x, y)

                        associate(expected => ieee_scalb(max(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        associate(expected => ieee_scalb(min(list_ref), k - k_ref))

                            if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                                error stop
                            end if

                        end associate

                        if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                    end associate

                end do

            end associate

        end associate

    end subroutine check_pair_real128



    subroutine test_real32

        real(real32), parameter :: list_s(*) = [ &!
            1.0_real32                            , &!
            nearest(1.0_real32, +1.0_real32) , &!
            1.5_real32                            , &!
            nearest(2.0_real32, -1.0_real32)   &!
        ]

        integer, parameter :: width = maxexponent(list_s) - minexponent(list_s)
        !! the largest `abs(j)` for which some `k` keeps both inputs normal

        integer :: i, magnitude

        logical :: found(maxval_index_found)



        found(:) = .false.

        do i = 1, size(list_s)

            call check_pair_real32( list_s(i), 0, found(:) )

            magnitude = 1

            do

                call check_pair_real32( list_s(i), +magnitude, found(:) )
                call check_pair_real32( list_s(i), -magnitude, found(:) )

                if (magnitude .eq. width) exit

                magnitude = min(2 * magnitude, width)

            end do

        end do

        if ( .not. all( found(:) ) ) error stop

    end subroutine test_real32



    subroutine test_real64

        real(real64), parameter :: list_s(*) = [ &!
            1.0_real64                            , &!
            nearest(1.0_real64, +1.0_real64) , &!
            1.5_real64                            , &!
            nearest(2.0_real64, -1.0_real64)   &!
        ]

        integer, parameter :: width = maxexponent(list_s) - minexponent(list_s)
        !! the largest `abs(j)` for which some `k` keeps both inputs normal

        integer :: i, magnitude

        logical :: found(maxval_index_found)



        found(:) = .false.

        do i = 1, size(list_s)

            call check_pair_real64( list_s(i), 0, found(:) )

            magnitude = 1

            do

                call check_pair_real64( list_s(i), +magnitude, found(:) )
                call check_pair_real64( list_s(i), -magnitude, found(:) )

                if (magnitude .eq. width) exit

                magnitude = min(2 * magnitude, width)

            end do

        end do

        if ( .not. all( found(:) ) ) error stop

    end subroutine test_real64



    subroutine test_real128

        real(real128), parameter :: list_s(*) = [ &!
            1.0_real128                            , &!
            nearest(1.0_real128, +1.0_real128) , &!
            1.5_real128                            , &!
            nearest(2.0_real128, -1.0_real128)   &!
        ]

        integer, parameter :: width = maxexponent(list_s) - minexponent(list_s)
        !! the largest `abs(j)` for which some `k` keeps both inputs normal

        integer :: i, magnitude

        logical :: found(maxval_index_found)



        found(:) = .false.

        do i = 1, size(list_s)

            call check_pair_real128( list_s(i), 0, found(:) )

            magnitude = 1

            do

                call check_pair_real128( list_s(i), +magnitude, found(:) )
                call check_pair_real128( list_s(i), -magnitude, found(:) )

                if (magnitude .eq. width) exit

                magnitude = min(2 * magnitude, width)

            end do

        end do

        if ( .not. all( found(:) ) ) error stop

    end subroutine test_real128

end program check_scaling
