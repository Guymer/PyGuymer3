PURE SUBROUTINE add(a, b, c)
    !f2py threadsafe

    ! Import standard modules ...
    USE, INTRINSIC :: ISO_C_BINDING

    IMPLICIT NONE

    ! Declare inputs/outputs ...
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: a
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: b
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: c

    ! Add them together ...
    c = a + b
END SUBROUTINE add
