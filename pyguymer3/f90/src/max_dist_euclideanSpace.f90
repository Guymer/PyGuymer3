SUBROUTINE max_dist_euclideanSpace(                                             &
    n,                                                                          &
    midLon,                                                                     &
    midLat,                                                                     &
    lons,                                                                       &
    lats,                                                                       &
    maxDist                                                                     &
)
    !f2py threadsafe

    ! Import standard modules ...
    USE, INTRINSIC :: ISO_C_BINDING

    ! Import my modules ...
    USE mod_safe, ONLY: sub_max_dist_euclideanSpace

    IMPLICIT NONE

    ! Declare input variables/outputs ...
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: n
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: midLon
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: midLat
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lons
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lats
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: maxDist

    ! **************************************************************************

    ! Call actual subroutine ...
    CALL sub_max_dist_euclideanSpace(                                           &
              n = n,                                                            &
         midLon = midLon,                                                       &
         midLat = midLat,                                                       &
           lons = lons,                                                         &
           lats = lats,                                                         &
        maxDist = maxDist                                                       &
    )
END SUBROUTINE max_dist_euclideanSpace
