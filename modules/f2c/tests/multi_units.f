      SUBROUTINE FIRST(N)
      INTEGER N
      N = 1
      END
      SUBROUTINE SECOND(N)
      INTEGER N
      N = 2
      END
      INTEGER FUNCTION IFUN(N)
      INTEGER N
      IFUN = N
      END
      DOUBLE PRECISION FUNCTION DFUN(X)
      DOUBLE PRECISION X
      DFUN = X
      END
      LOGICAL FUNCTION LFUN(N)
      INTEGER N
      LFUN = N .GT. 0
      END
      COMPLEX FUNCTION CFUN(X)
      REAL X
      CFUN = CMPLX(X, X)
      END
      CHARACTER*4 FUNCTION SFUN()
      SFUN = 'ABCD'
      END
      INTEGER*8 FUNCTION BIG(N)
      INTEGER*8 N, M
      M = 5
      BIG = N * 100000 + N**2
      WRITE(*,*) BIG
      END
      SUBROUTINE WITHENT(X)
      REAL X
      X = 1
      RETURN
      ENTRY OTHER(X)
      X = 2
      END
      BLOCK DATA BD
      COMMON /C/ A
      DATA A /1.0/
      END
