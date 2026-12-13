#!/usr/bin/env python3

# Import standard modules ...
import math
import pathlib

# Import special modules ...
try:
    import cartopy
    cartopy.config.update(
        {
            "cache_dir" : pathlib.PosixPath("~/.local/share/cartopy").expanduser(),
        }
    )
except:
    raise Exception("\"cartopy\" is not installed; run \"pip install --user Cartopy\"") from None
try:
    import shapely
    import shapely.geometry
except:
    raise Exception("\"shapely\" is not installed; run \"pip install --user Shapely\"") from None

# Set constants ...
# NOTE: See https://cartopy.readthedocs.io/stable/gallery/lines_and_polygons/effects_of_the_ellipse.html
EARTH = shapely.geometry.polygon.Polygon(
    shapely.geometry.polygon.LinearRing(
        [
            (-180.0, +90.0),
            (-180.0, -90.0),
            (+180.0, -90.0),
            (+180.0, +90.0),
            (-180.0, +90.0),
        ]
    )
)
EARTH_MOON_DISTANCE = 385000000.0                                               # [m]
RADIUS_OF_EARTH = 6371008.8                                                     # [m]
WGS84 = cartopy.crs.Globe(ellipse = "WGS84")

# Set derived constants ...
# NOTE: See https://cartopy.readthedocs.io/stable/gallery/lines_and_polygons/effects_of_the_ellipse.html
CIRCUMFERENCE_OF_EARTH = 2.0 * math.pi * RADIUS_OF_EARTH                        # [m]
DIAMETER_OF_EARTH = 2.0 * RADIUS_OF_EARTH                                       # [m]
EQUALEARTH = cartopy.crs.EqualEarth(globe = WGS84)
GEODETIC = cartopy.crs.Geodetic(globe = WGS84)
OSGB = cartopy.crs.OSGB()
PLATECARREE = cartopy.crs.PlateCarree(globe = WGS84)
RESOLUTION_OF_EARTH = CIRCUMFERENCE_OF_EARTH / 360.0                            # [m/°]
SURFACE_AREA_OF_EARTH = math.pi * pow(RADIUS_OF_EARTH, 2)                       # [m]

# Set limits ...
# NOTE: Running "python3.13 scripts/plotLimitOfVincenty.py --degree-interval 1"
#       tells me that the minimum maximum distance which the Vincenty formula
#       works is 19,970 km (which, looking at the associated PNG, occurs for
#       origins on the equator).
# NOTE: To run the script, you need to disable the "dist <= MAXIMUM_VINCENTY"
#       assert statement in "buffer_CoordinateSequence()" so as to truly push
#       the algorithm.
MAXIMUM_VINCENTY = 19970.0e3                                                    # [m]
