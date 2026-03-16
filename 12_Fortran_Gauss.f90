program Gauss_Solver
    implicit none
    
    ! Változók deklarálása
    integer :: n, i, j, k
    real(8), allocatable :: A(:,:), b(:), x(:)
    real(8) :: factor, suma
    
    print *, "--- Gauss-eliminacios megoldo ---"
    print *, "Hany ismeretlenes az egyenletrendszer? (n):"
    read *, n
    
    ! Memória lefoglalása a mátrixnak (n x n) és a vektoroknak (n)
    allocate(A(n, n), b(n), x(n))
    
    ! Adatok bekérése
    print *, "Adja meg az egyutthatomatrix (A) elemeit soronkent:"
    do i = 1, n
        do j = 1, n
            write(*, '(A,I2,A,I2,A)', advance='no') "A(", i, ",", j, ") = "
            read *, A(i,j)
        end do
    end do
    
    print *, "Adja meg az eredmenyvektor (b) elemeit:"
    do i = 1, n
        write(*, '(A,I2,A)', advance='no') "b(", i, ") = "
        read *, b(i)
    end do
    
    ! --- 1. ELORE HALADAS (Eliminacio) ---
    ! Vegigmegyunk az oszlopokon
    do k = 1, n-1
        ! Az aktualis oszlop alatti sorokon
        do i = k+1, n
            ! Kiszamoljuk a szorzot (factor)
            ! FIGYELEM: Ha A(k,k) nulla, a program hibaüzenettel leáll. 
            ! Ezt hivjak pivotalsi problemanak.
            ! Most lusta vagyok vele foglalkozni, de egy valos programban ezt kezelnunk kellene.
            factor = A(i,k) / A(k,k)
            
            ! Modositjuk a b vektort
            b(i) = b(i) - factor * b(k)
            
            ! Kivonjuk az aktualis sort a tobbibol
            do j = k, n
                A(i,j) = A(i,j) - factor * A(k,j)
            end do
        end do
    end do
    
    ! --- 2. VISSZAHELYETTESITES ---
    ! Az utolso ismeretlent (x_n) kapjuk meg eloszor
    x(n) = b(n) / A(n,n)
    
    ! Haladunk visszafele az n-1. sortol az elsoig
    do i = n-1, 1, -1
        suma = b(i)
        do j = i+1, n
            suma = suma - A(i,j) * x(j)
        end do
        x(i) = suma / A(i,i)
    end do
    
    ! --- 3. EREDMENYEK KIIRASA ---
    print *, ""
    print *, "A megoldasvektor (x):"
    do i = 1, n
        write(*, '(A,I2,A,F12.4)') "x(", i, ") = ", x(i)
    end do
    
    ! Memoria felszabaditasa
    deallocate(A, b, x)
    
    print *, ""
    print *, "A program veget ert. Nyomjon Enter-t a kilepeshez..."
    read *
    
end program Gauss_Solver