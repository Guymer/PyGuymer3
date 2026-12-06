SUBROUTINE find_min_max_dist_bearing_geodesicSpace(                             &
    n,                                                                          &
    midLon,                                                                     &
    midLat,                                                                     &
    lons,                                                                       &
    lats,                                                                       &
    bestAng,                                                                    &
    angConv,                                                                    &
    angHalfRange,                                                               &
    debug,                                                                      &
    dist,                                                                       &
    eps,                                                                        &
    nAng,                                                                       &
    nAngIter,                                                                   &
    nDistIter,                                                                  &
    nMax,                                                                       &
    startAng                                                                    &
)
    !f2py threadsafe

    ! Import standard modules ...
    USE, INTRINSIC :: ISO_C_BINDING
    USE, INTRINSIC :: ISO_FORTRAN_ENV

    ! Import my modules ...
    USE mod_safe, ONLY: sub_find_min_max_dist_bearing_geodesicSpace

    IMPLICIT NONE

    ! Declare input variables/outputs ...
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: n
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: midLon
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: midLat
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lons
    REAL(kind = C_DOUBLE), DIMENSION(n), INTENT(IN)                             :: lats
    REAL(kind = C_DOUBLE), INTENT(OUT)                                          :: bestAng

    ! Declare optional input variables/outputs ...
    LOGICAL, INTENT(IN)                                                         :: debug
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nAng
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nAngIter
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nDistIter
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nMax
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: angConv
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: angHalfRange
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: dist
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: eps
    REAL(kind = C_DOUBLE), INTENT(IN)                                           :: startAng

    ! **************************************************************************

    ! Call actual subroutine ...
    CALL sub_find_min_max_dist_bearing_geodesicSpace(                           &
                   n = n,                                                       &
              midLon = midLon,                                                  &
              midLat = midLat,                                                  &
                lons = lons,                                                    &
                lats = lats,                                                    &
             bestAng = bestAng,                                                 &
             angConv = angConv,                                                 &
        angHalfRange = angHalfRange,                                            &
               debug = LOGICAL(debug, kind = INT8),                             &
                dist = dist,                                                    &
                 eps = eps,                                                     &
            iAngIter = 1_INT64,                                                 &
           iDistIter = 1_INT64,                                                 &
             iRefine = 1_INT64,                                                 &
                nAng = nAng,                                                    &
            nAngIter = nAngIter,                                                &
           nDistIter = nDistIter,                                               &
                nMax = nMax,                                                    &
             nRefine = 1_INT64,                                                 &
            startAng = startAng                                                 &
    )
END SUBROUTINE find_min_max_dist_bearing_geodesicSpace
