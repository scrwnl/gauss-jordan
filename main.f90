program main
    implicit none

    integer :: i, j, k
    real :: p, d

    real :: a(3,4);
    a(1, :) = [2.0, 3.0, 1.0, 4.0]
    a(2, :) = [4.0, 1.0, -3.0, -2.0]
    a(3, :) = [-1.0, 2.0, 2.0, 2.0]


    print*, "matrix a:"
    do i = 1, size(a(:,1))
        do j = 1, size(a(1, :))
            write(*, fmt = '(F5.2, " ")', advance = 'no') a(i,j)
        end do
        write(*,*)
    end do

    print*, "Apply Gauss-Jordan elimination"
    do k = 1, size(a(:, 1))
        p = a(k,k)
        do j = k, size(a(1, :))
            a(k, j) = a(k, j) / p
        end do
        do i = 1, size(a(:, 1))
            if ( i .ne. k ) then
                d = a(i, k)
                do j = k, size(a(1, :))
                    a(i, j) = a(i, j) - d * a(k, j)
                end do
            end if
        end do
    end do

    print*, "matrix a:"
    do i = 1, size(a(:,1))
        do j = 1, size(a(1, :))
            write(*, fmt = '(F5.2, " ")', advance = 'no') a(i,j)
        end do
        write(*,*)
    end do

end program main