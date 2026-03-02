program henon_attractor
    integer :: i
    integer, parameter :: N = 100
    real(kind(0.0d0)) :: d, x, xprime, x_next, xprime_next, y, yprime, y_next, yprime_next
    real(kind(0.0d0)), parameter :: a=1.4d0, b=0.3d0

    x=0.631d0
    y=0.189d0
    xprime=0.630d0
    yprime=0.190d0

    open(unit=11, file="henonq2.dat", status="replace")

    do i = 1, N 
        x_next = 1.0 + y - a * (x**2)
        y_next = b*x 
        xprime_next = 1.0 + yprime - a * (xprime**2)
        yprime_next = b*xprime

        x=x_next
        y=y_next
        xprime=xprime_next
        yprime=yprime_next

        d= sqrt((x-xprime)**2+(y-yprime)**2)
        
        write(11,*) i-1, d
        
    end do
    close(11)
end program henon_attractor

