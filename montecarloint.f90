program integration
    implicit none
    integer :: i, n, k
    integer :: count_valid
    integer, dimension(3) :: n_values
    real(kind(0.0d0)) :: x, y, f_val
    real(kind(0.0d0)) :: integral_rej, integral_mean
    real(kind(0.0d0)) :: sum_f, sum_f2, mean_f, mean_f2
    real(kind(0.0d0)) :: sigma, sigma_n
    real(kind(0.0d0)) :: H, A
    real(kind(0.0d0)) :: rand_nums(2)

    ! Initialise
    call random_seed()

    n_values(1) = 100
    n_values(2) = 1000
    n_values(3) = 10000

    open(20, file='integration_results.dat', status='replace')
    write(20, *) "N", "  ", "Int_Rej", "  ", "Int_Mean", "  ", "Sigma_N"

    write(20, *) "--- 4 * sqrt(1 - x^2) ---"

    H = 4.0d0
    A = 4.0d0

    do k = 1, 3
        n = n_values(k)
        
        !Acceptance-Rejection
        count_valid = 0
        do i = 1, n
            call random_number(rand_nums)
            x = rand_nums(1)       
            y = rand_nums(2) * H   

            f_val = 4.0d0 * sqrt(1.0d0 - x**2)

            if (y <= f_val) then
                count_valid = count_valid + 1
            end if
        end do
        integral_rej = (real(count_valid, kind(0.0d0)) / real(n, kind(0.0d0))) * A

        !Mean
        sum_f = 0.0d0
        sum_f2 = 0.0d0
        
        do i = 1, n
            call random_number(x)
            
            f_val = 4.0d0 * sqrt(1.0d0 - x**2)
            
            sum_f = sum_f + f_val
            sum_f2 = sum_f2 + (f_val**2)
        end do
        
        mean_f = sum_f / real(n, kind(0.0d0))
        mean_f2 = sum_f2 / real(n, kind(0.0d0))
        
        integral_mean = mean_f
        
        sigma = sqrt(abs(mean_f2 - mean_f**2))
        sigma_n = sigma / sqrt(real(n, kind(0.0d0)))

        write(20, *) n, integral_rej, integral_mean, sigma_n
    end do

    write(20, *) "--- exp(-x^2) ---"

    H = 1.0d0
    A = 1.0d0

    do k = 1, 3
        n = n_values(k)
        
        !Acceptance-Rejection
        count_valid = 0
        do i = 1, n
            call random_number(rand_nums)
            x = rand_nums(1)      
            y = rand_nums(2) * H   

            f_val = exp(-x**2)

            if (y <= f_val) then
                count_valid = count_valid + 1
            end if
        end do
        integral_rej = (real(count_valid, kind(0.0d0)) / real(n, kind(0.0d0))) * A

        !Mean
        sum_f = 0.0d0
        sum_f2 = 0.0d0
        
        do i = 1, n
            call random_number(x)
            
            f_val = exp(-x**2)
            
            sum_f = sum_f + f_val
            sum_f2 = sum_f2 + (f_val**2)
        end do
        
        mean_f = sum_f / real(n, kind(0.0d0))
        mean_f2 = sum_f2 / real(n, kind(0.0d0))
        
        integral_mean = mean_f
        
        sigma = sqrt(abs(mean_f2 - mean_f**2))
        sigma_n = sigma / sqrt(real(n, kind(0.0d0)))

        write(20, *) n, integral_rej, integral_mean, sigma_n
    end do

    close(20)

end program integration