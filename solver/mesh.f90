module mesh
    use parameters
    implicit none
    
    !-----------------------------------------------------------------
    !--------------------------- Declarations : ----------------------
    
    real(8)                          :: dx, dy
    real(8), dimension(nx)           :: x_center
    real(8), dimension(ny)           :: y_center
    real(8), dimension(nx+1)         :: x_face
    real(8), dimension(ny+1)         :: y_face
  
contains
SUBROUTINE build_mesh
    integer  :: i, j

    dx = Lx / nx ; dy = Ly / ny

    do i = 1,nx
        x_center(i) = dx/2 + (i-1)*dx
        x_face(i)   = (i-1)*dx
    end do
    x_face(nx+1)    = Lx

    do j = 1,ny
        y_center(j) = dy/2 + (j-1)*dy
        y_face(j)   = (j-1)*dy
    end do
    y_face(ny+1)          = Ly
  

end SUBROUTINE build_mesh   
end module mesh
