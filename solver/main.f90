program main
    use mesh
    use discretization
    implicit none

    real(8), dimension(nx,ny)  :: aP, aE, aW, aN, aS, b

    call build_mesh
    call coefs_poisson(aP, aE, aW, aN, aS, b)

    

    print*, "aP(1,1) = ", aP(1,1)
    print*, "aP(2,1) = ", aP(2,1)
    print*, "aP(2,2) = ", aP(2,2)
    
end program main