MODULE funcs
    IMPLICIT NONE

    PRIVATE

    PUBLIC add,                                                                 &
        buffer_point_crudely,                                                   &
        buffer_points_crudely,                                                  &
        find_middle_of_locs_euclideanBox,                                       &
        find_middle_of_locs_euclideanCircle,                                    &
        find_middle_of_locs_geodesicBox,                                        &
        find_middle_of_locs_geodesicCircle,                                     &
        find_min_max_dist_bearing_euclideanSpace,                               &
        find_min_max_dist_bearing_geodesicSpace,                                &
        max_dist_euclideanSpace,                                                &
        max_dist_geodesicSpace,                                                 &
        shrink_image

    CONTAINS

    ! Include functions and subroutines ...
    INCLUDE "src/add.f90"
    INCLUDE "src/buffer_point_crudely.f90"
    INCLUDE "src/buffer_points_crudely.f90"
    INCLUDE "src/find_middle_of_locs_euclideanBox.f90"
    INCLUDE "src/find_middle_of_locs_euclideanCircle.f90"
    INCLUDE "src/find_middle_of_locs_geodesicBox.f90"
    INCLUDE "src/find_middle_of_locs_geodesicCircle.f90"
    INCLUDE "src/find_min_max_dist_bearing_euclideanSpace.f90"
    INCLUDE "src/find_min_max_dist_bearing_geodesicSpace.f90"
    INCLUDE "src/max_dist_euclideanSpace.f90"
    INCLUDE "src/max_dist_geodesicSpace.f90"
    INCLUDE "src/shrink_image.f90"
END MODULE funcs
