program random_walk
    implicit none
    integer :: i, w, k
    integer :: n_steps
    integer :: n_walks
    integer :: x_pos, y_pos
    integer, dimension(3) :: walks_array
    real(kind(0.0d0)) :: rand_val
    real(kind(0.0d0)) :: r2_sum, r2_mean

    call random_seed()

    walks_array(1) = 100
    walks_array(2) = 1000
    walks_array(3) = 10000

    n_steps = 100 

    open(30, file='random_walk_results.dat', status='replace')
    write(30, *) "Walks", "  ", "Mean_r2", "  ", "Real_r2"

    do k = 1, 3
        n_walks = walks_array(k)
        r2_sum = 0.0d0
        
        do w = 1, n_walks
            x_pos = 0
            y_pos = 0
            
            do i = 1, n_steps
                call random_number(rand_val)
                if (rand_val < 0.25d0) then
                    x_pos = x_pos + 1
                else if (rand_val < 0.50d0) then
                    x_pos = x_pos - 1
                else if (rand_val < 0.75d0) then
                    y_pos = y_pos + 1
                else
                    y_pos = y_pos - 1
                end if
            end do
            
            r2_sum = r2_sum + real(x_pos**2 + y_pos**2, kind(0.0d0))
        end do
        
        r2_mean = r2_sum / real(n_walks, kind(0.0d0))
        write(30, *) n_walks, r2_mean, real(n_steps, kind(0.0d0))
    end do

    close(30)

end program random_walk