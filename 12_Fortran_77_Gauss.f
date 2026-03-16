      PROGRAM GAUSS_RETRO
      IMPLICIT NONE

C     VALTOZOK DEKLARALASA (MAX 10X10-ES MATRIX)
      INTEGER N, I, J, K
      DOUBLE PRECISION A(10,10), B(10), X(10)
      DOUBLE PRECISION FACTOR, SUMA

      WRITE(*,*) 'GAUSS MEGOLDO (FORTRAN 77)'
      WRITE(*,*) 'HANY ISMERETLENES? (MAX 10):'
      READ(*,*) N

      IF (N .GT. 10) THEN
          WRITE(*,*) 'HIBA: TUL NAGY MATRIX!'
          STOP
      ENDIF

C     ADATOK BEKERESE
      DO 10 I = 1, N
          DO 20 J = 1, N
              WRITE(*,100) I, J
              READ(*,*) A(I,J)
   20     CONTINUE
   10 CONTINUE

      DO 30 I = 1, N
          WRITE(*,110) I
          READ(*,*) B(I)
   30 CONTINUE

C     --- 1. ELORE HALADAS (ELIMINACIO) ---
      DO 40 K = 1, N-1
          DO 50 I = K+1, N
              FACTOR = A(I,K) / A(K,K)
              B(I) = B(I) - FACTOR * B(K)
              DO 60 J = K, N
                  A(I,J) = A(I,J) - FACTOR * A(K,J)
   60         CONTINUE
   50     CONTINUE
   40 CONTINUE

C     --- 2. VISSZAHELYETTESITES ---
      X(N) = B(N) / A(N,N)
      DO 70 I = N-1, 1, -1
          SUMA = B(I)
          DO 80 J = I+1, N
              SUMA = SUMA - A(I,J) * X(J)
   80     CONTINUE
          X(I) = SUMA / A(I,I)
   70 CONTINUE

C     EREDMENYEK KIIRASA
      WRITE(*,*) 'EREDMENYEK:'
      DO 90 I = 1, N
          WRITE(*,120) I, X(I)
   90 CONTINUE

      WRITE(*,*) 'NYOMJON ENTER-T A KILEPESHEZ...'
      READ(*,*)

C     FORMATUMOK (AZ 1-5. OSZLOPBAN VANNAK A SZAMOK!)
  100 FORMAT(' A(', I1, ',', I1, ') = ', $)
  110 FORMAT(' b(', I1, ') = ', $)
  120 FORMAT(' x(', I1, ') = ', F10.4)

      END