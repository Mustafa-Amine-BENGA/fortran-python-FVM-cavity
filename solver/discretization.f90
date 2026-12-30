module discretization
    use mesh
    use parameters
    implicit none
    
    
contains
    SUBROUTINE coefs_poisson(aP, aE, aW, aN, aS, b)
        integer :: i,j
        real(8), dimension(nx,ny), intent(out)  :: aP, aE, aW, aN, aS, b
        real(8)                                 :: D_wall, S, y_len, x_len

        do j = 1,ny
            do i = 1,nx
                
                x_len = (x_face(i+1) - x_face(i))
                y_len = (y_face(j+1) - y_face(j))
                D_wall = 0
                if(i == nx) then
                    aE(i,j) = 0
                    D_wall = D_wall + y_len / ((x_face(nx+1) - x_center(nx)))
                else
                    aE(i,j) = (y_face(j+1) - y_face(j))/(x_center(i+1) - x_center(i))
                end if

              
                if(i == 1) then
                    aW(i,j) = 0
                    D_wall = D_wall + y_len / ((x_center(1) - x_face(1)))
                else
                    aW(i,j) = (y_face(j+1) - y_face(j))/(x_center(i) - x_center(i-1))
                end if

                
                if(j == 1) then
                    aS(i,j) = 0
                    D_wall = D_wall + x_len / ((y_center(1) - y_face(1)))
                else
                    aS(i,j) = (x_face(i+1) - x_face(i))/(y_center(j) - y_center(j-1))
                end if

                
                if(j == ny) then
                    aN(i,j) = 0
                    D_wall = D_wall + x_len / ((y_face(ny+1) - y_center(ny)))
                else
                    aN(i,j) = (x_face(i+1) - x_face(i))/(y_center(j+1) - y_center(j))
                end if

                aP(i,j) = aE(i,j) + aW(i,j) + aN(i,j) + aS(i,j) + D_wall
                S = 2*pi**2 * sin(pi*x_center(i)) * sin(pi*y_center(j))
                b(i,j)  = S * x_len * y_len
                
            end do
        end do

        
    end SUBROUTINE coefs_poisson

        
end module discretization