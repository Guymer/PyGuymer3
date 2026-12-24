SUBROUTINE shrink_image(                                                        &
    ny,                                                                         &
    nx,                                                                         &
    nc,                                                                         &
    image,                                                                      &
    shrinkFactor,                                                               &
    nShrunkenY,                                                                 &
    nShrunkenX,                                                                 &
    shrunkenImage                                                               &
)
    !f2py threadsafe

    ! Import standard modules ...
    USE, INTRINSIC :: ISO_C_BINDING

    ! Import my modules ...
    USE mod_safe, ONLY: func_mean

    IMPLICIT NONE

    ! Declare input variables/outputs ...
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: ny
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nx
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nc
    INTEGER(kind = C_SIGNED_CHAR), DIMENSION(ny, nx, nc), INTENT(IN)            :: image
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: shrinkFactor
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nShrunkenY
    INTEGER(kind = C_LONG_LONG), INTENT(IN)                                     :: nShrunkenX
    INTEGER(kind = C_SIGNED_CHAR), DIMENSION(nShrunkenY, nShrunkenX, nc), INTENT(OUT) :: shrunkenImage

    ! Declare variables ...
    INTEGER(kind = C_LONG_LONG)                                                 :: ic
    INTEGER(kind = C_LONG_LONG)                                                 :: ix
    INTEGER(kind = C_LONG_LONG)                                                 :: ixlo
    INTEGER(kind = C_LONG_LONG)                                                 :: ixhi
    INTEGER(kind = C_LONG_LONG)                                                 :: iy
    INTEGER(kind = C_LONG_LONG)                                                 :: iylo
    INTEGER(kind = C_LONG_LONG)                                                 :: iyhi

    ! **************************************************************************

    !$omp parallel                                                              &
    !$omp default(none)                                                         &
    !$omp private(ic)                                                           &
    !$omp private(ix)                                                           &
    !$omp private(ixlo)                                                         &
    !$omp private(ixhi)                                                         &
    !$omp private(iy)                                                           &
    !$omp private(iylo)                                                         &
    !$omp private(iyhi)                                                         &
    !$omp shared(image)                                                         &
    !$omp shared(nc)                                                            &
    !$omp shared(nShrunkenX)                                                    &
    !$omp shared(nShrunkenY)                                                    &
    !$omp shared(shrinkFactor)                                                  &
    !$omp shared(shrunkenImage)
        !$omp do                                                                &
        !$omp schedule(dynamic)
            ! Loop over shrunken y-axis ...
            DO iy = 1_C_LONG_LONG, nShrunkenY
                ! Find the extent of the shrunken element ...
                iylo = (iy - 1_C_LONG_LONG) * shrinkFactor + 1_C_LONG_LONG
                iyhi =  iy                  * shrinkFactor

                ! Loop over shrunken x-axis ...
                DO ix = 1_C_LONG_LONG, nShrunkenX
                    ! Find the extent of the shrunken element ...
                    ixlo = (ix - 1_C_LONG_LONG) * shrinkFactor + 1_C_LONG_LONG
                    ixhi =  ix                  * shrinkFactor

                    ! Loop over c-axis ...
                    DO ic = 1_C_LONG_LONG, nc
                        ! Find the average value ...
                        shrunkenImage(iy, ix, ic) = func_mean(                  &
                            shrinkFactor,                                       &
                            shrinkFactor,                                       &
                            image(iylo:iyhi, ixlo:ixhi, ic)                     &
                        )
                    END DO
                END DO
            END DO
        !$omp end do
    !$omp end parallel
END SUBROUTINE shrink_image
