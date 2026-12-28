program check_sum_overflow
    !! Check the inputs whose sum `x + y` overflows:
    !! AGM(x, y) == 2**k * AGM(2**(-k) * x, 2**(-k) * y),
    !! where the sum of the inputs on the right-hand side does not overflow.
    !!
    !! The pairs are `x = huge` and `y = s * 2**e`, where
    !!
    !! - the significand `s` is the smallest, the next to the smallest,
    !!   the middle and the largest value in [1, 2), and
    !! - the exponent `e` sweeps [maxexponent - digits - 2, maxexponent - 1].
    !!
    !! `x + y` overflows if and only if `y` is at least half the ulp of `huge`,
    !! that is, `e >= maxexponent - digits - 1`.
    !! So the sweep covers both sides of this limit, up to `y` near `huge`.

    use, intrinsic :: iso_fortran_env, only: real32
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: iso_fortran_env, only: real128

    use, intrinsic :: ieee_arithmetic, only: ieee_scalb

    use, non_intrinsic :: arithmetic_geometric_mean_fortran

    use, non_intrinsic :: ieee_class_fortran



    implicit none



    integer, parameter :: maxexponent_real32 = maxexponent(0.0_real32)
    integer, parameter :: maxexponent_real64 = maxexponent(0.0_real64)
    integer, parameter :: maxexponent_real128 = maxexponent(0.0_real128)



    call test_real32
    call test_real64
    call test_real128



    contains



    subroutine test_real32

        real(real32), parameter :: x = huge(0.0_real32)

        integer, parameter :: e_min = maxexponent_real32 - digits(x) - 2

        integer, parameter :: e_max = maxexponent_real32 - 1

        real(real32), parameter :: list_s(*) = [ &!
            1.0_real32                            , &!
            nearest(1.0_real32, +1.0_real32) , &!
            1.5_real32                            , &!
            nearest(2.0_real32, -1.0_real32)   &!
        ]

        integer, parameter :: k = 1
        !! the smallest `k` that keeps the sum of the scaled inputs at most `huge`



        integer :: e, i

        type(arithmetic_geometric_mean_real32_type) :: list_ref, list



        do i = 1, size(list_s)

            do e = e_min, e_max

                associate(y => ieee_scalb(list_s(i), e))

                    ! `x + y` overflows if and only if `e .gt. e_min`

                    if ( is_ieee_positive_inf(x + y) .neqv. (e .gt. e_min) ) then
                        error stop
                    end if



                    associate( &!
                        x_ref => ieee_scalb(x, -k) , &!
                        y_ref => ieee_scalb(y, -k)   &!
                    )

                        if ( is_ieee_positive_inf(x_ref + y_ref) ) then
                            error stop
                        end if

                        call list_ref%compute(x = x_ref, y = y_ref)

                    end associate



                    associate( &!
                        expected => ieee_scalb(max(list_ref), k)    , &!
                        agm      => arithmetic_geometric_mean(x, y)   &!
                    )

                        if ( .not. is_ieee_positive_zero(agm - expected) ) then
                            error stop
                        end if

                    end associate

                    call list%compute(x, y)

                    associate(expected => ieee_scalb(max(list_ref), k))

                        if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    associate(expected => ieee_scalb(min(list_ref), k))

                        if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                end associate

            end do

        end do

    end subroutine test_real32



    subroutine test_real64

        real(real64), parameter :: x = huge(0.0_real64)

        integer, parameter :: e_min = maxexponent_real64 - digits(x) - 2

        integer, parameter :: e_max = maxexponent_real64 - 1

        real(real64), parameter :: list_s(*) = [ &!
            1.0_real64                            , &!
            nearest(1.0_real64, +1.0_real64) , &!
            1.5_real64                            , &!
            nearest(2.0_real64, -1.0_real64)   &!
        ]

        integer, parameter :: k = 1
        !! the smallest `k` that keeps the sum of the scaled inputs at most `huge`



        integer :: e, i

        type(arithmetic_geometric_mean_real64_type) :: list_ref, list



        do i = 1, size(list_s)

            do e = e_min, e_max

                associate(y => ieee_scalb(list_s(i), e))

                    ! `x + y` overflows if and only if `e .gt. e_min`

                    if ( is_ieee_positive_inf(x + y) .neqv. (e .gt. e_min) ) then
                        error stop
                    end if



                    associate( &!
                        x_ref => ieee_scalb(x, -k) , &!
                        y_ref => ieee_scalb(y, -k)   &!
                    )

                        if ( is_ieee_positive_inf(x_ref + y_ref) ) then
                            error stop
                        end if

                        call list_ref%compute(x = x_ref, y = y_ref)

                    end associate



                    associate( &!
                        expected => ieee_scalb(max(list_ref), k)    , &!
                        agm      => arithmetic_geometric_mean(x, y)   &!
                    )

                        if ( .not. is_ieee_positive_zero(agm - expected) ) then
                            error stop
                        end if

                    end associate

                    call list%compute(x, y)

                    associate(expected => ieee_scalb(max(list_ref), k))

                        if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    associate(expected => ieee_scalb(min(list_ref), k))

                        if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                end associate

            end do

        end do

    end subroutine test_real64



    subroutine test_real128

        real(real128), parameter :: x = huge(0.0_real128)

        integer, parameter :: e_min = maxexponent_real128 - digits(x) - 2

        integer, parameter :: e_max = maxexponent_real128 - 1

        real(real128), parameter :: list_s(*) = [ &!
            1.0_real128                            , &!
            nearest(1.0_real128, +1.0_real128) , &!
            1.5_real128                            , &!
            nearest(2.0_real128, -1.0_real128)   &!
        ]

        integer, parameter :: k = 1
        !! the smallest `k` that keeps the sum of the scaled inputs at most `huge`



        integer :: e, i

        type(arithmetic_geometric_mean_real128_type) :: list_ref, list



        do i = 1, size(list_s)

            do e = e_min, e_max

                associate(y => ieee_scalb(list_s(i), e))

                    ! `x + y` overflows if and only if `e .gt. e_min`

                    if ( is_ieee_positive_inf(x + y) .neqv. (e .gt. e_min) ) then
                        error stop
                    end if



                    associate( &!
                        x_ref => ieee_scalb(x, -k) , &!
                        y_ref => ieee_scalb(y, -k)   &!
                    )

                        if ( is_ieee_positive_inf(x_ref + y_ref) ) then
                            error stop
                        end if

                        call list_ref%compute(x = x_ref, y = y_ref)

                    end associate



                    associate( &!
                        expected => ieee_scalb(max(list_ref), k)    , &!
                        agm      => arithmetic_geometric_mean(x, y)   &!
                    )

                        if ( .not. is_ieee_positive_zero(agm - expected) ) then
                            error stop
                        end if

                    end associate

                    call list%compute(x, y)

                    associate(expected => ieee_scalb(max(list_ref), k))

                        if ( .not. is_ieee_positive_zero(max(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    associate(expected => ieee_scalb(min(list_ref), k))

                        if ( .not. is_ieee_positive_zero(min(list) - expected) ) then
                            error stop
                        end if

                    end associate

                    if ( n_iter(list) .ne. n_iter(list_ref) ) error stop

                end associate

            end do

        end do

    end subroutine test_real128

end program check_sum_overflow
