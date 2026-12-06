SUBROUTINE find_middle_of_locs_geodesicCircle(                                  &
    n,                                                                          &
    lons,                                                                       &
    lats,                                                                       &
    midLon,                                                                     &
    midLat,                                                                     &
    maxDist,                                                                    &
    angConv,                                                                    &
    debug,                                                                      &
    dist,                                                                       &
    eps,                                                                        &
    nAng,                                                                       &
    nAngIter,                                                                   &
    nDistIter,                                                                  &
    nMax,                                                                       &
    nRefine                                                                     &
)
    !f2py threadsafe

    ! Import standard modules ...
    USE, INTRINSIC :: ISO_C_BINDING
    USE, INTRINSIC :: ISO_FORTRAN_ENV

    ! Import my modules ...
    USE mod_safe, ONLY: sub_find_middle_of_locs_geodesicCircle

    IMPLICIT NONE

    ! Declare input variables/outputs ...
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: n
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lons
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lats
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: midLon
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: midLat
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: maxDist

    ! Declare optional input variables/outputs ...
    LOGICAL, INTENT(IN)                                                         :: debug
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nAng
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nAngIter
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nDistIter
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nMax
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nRefine
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: angConv
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: dist
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: eps

    ! **************************************************************************

    ! Call actual subroutine ...
    CALL sub_find_middle_of_locs_geodesicCircle(                                &
                n = n,                                                          &
             lons = lons,                                                       &
             lats = lats,                                                       &
           midLon = midLon,                                                     &
           midLat = midLat,                                                     &
          maxDist = maxDist,                                                    &
          angConv = angConv,                                                    &
            debug = LOGICAL(debug, kind = INT8),                                &
             dist = dist,                                                       &
              eps = eps,                                                        &
          iRefine = 1_INT64,                                                    &
             nAng = nAng,                                                       &
         nAngIter = nAngIter,                                                   &
        nDistIter = nDistIter,                                                  &
             nMax = nMax,                                                       &
          nRefine = nRefine                                                     &
    )
END SUBROUTINE find_middle_of_locs_geodesicCircle
