#!/usr/bin/env python3

# Use the proper idiom in the main module ...
# NOTE: See https://docs.python.org/3.13/library/multiprocessing.html#the-spawn-and-forkserver-start-methods
if __name__ == "__main__":
    # Import standard modules ...
    import argparse
    import json
    import os
    import pathlib
    import shutil
    import sys
    import warnings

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
        import matplotlib
        matplotlib.rcParams.update(
            {
                       "axes.xmargin" : 0.01,
                       "axes.ymargin" : 0.01,
                            "backend" : "Agg",                                  # NOTE: See https://matplotlib.org/stable/gallery/user_interfaces/canvasagg.html
                         "figure.dpi" : 300,
                     "figure.figsize" : (9.6, 7.2),                             # NOTE: See https://github.com/Guymer/misc/blob/main/README.md#matplotlib-figure-sizes
                          "font.size" : 8,
                "image.interpolation" : "none",                                 # NOTE: See https://matplotlib.org/stable/gallery/images_contours_and_fields/interpolation_methods.html
                     "image.resample" : False,
            }
        )
        import matplotlib.pyplot
    except:
        raise Exception("\"matplotlib\" is not installed; run \"pip install --user matplotlib\"") from None
    try:
        import numpy
    except:
        raise Exception("\"numpy\" is not installed; run \"pip install --user numpy\"") from None
    try:
        import shapely
        import shapely.geometry
    except:
        raise Exception("\"shapely\" is not installed; run \"pip install --user Shapely\"") from None

    # Import my modules ...
    try:
        import pyguymer3
        import pyguymer3.geo
        import pyguymer3.image
    except:
        raise Exception("\"pyguymer3\" is not installed; run \"pip install --user PyGuymer3\"") from None

    # **************************************************************************

    # Create argument parser and parse the arguments ...
    parser = argparse.ArgumentParser(
           allow_abbrev = False,
            description = "Demonstrate the nuances of finding the middle of a collection of locations.",
        formatter_class = argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument(
        "--absolute-path-to-repository",
        default = os.path.dirname(os.path.dirname(__file__)),
           dest = "absPathToRepo",
           help = "the absolute path to the PyGuymer3 repository",
           type = str,
    )
    parser.add_argument(
        "--angle-convergence",
        default = 0.001,
           dest = "angConv",
           help = "the angle change which classifies as converged (in degrees)",
           type = float,
    )
    parser.add_argument(
        "--chunksize",
        default = 1048576,
           help = "the size of the chunks of any files which are read in (in bytes)",
           type = int,
    )
    parser.add_argument(
        "--debug",
        action = "store_true",
          help = "print debug messages",
    )
    parser.add_argument(
        "--dont-attempt-FORTRAN",
        action = "store_true",
          dest = "dontAttemptFortran",
          help = "don't attempt to use FORTRAN",
    )
    parser.add_argument(
        "--dont-make-plots",
        action = "store_true",
          dest = "dontMakePlots",
          help = "don't make the plots (only make the [Geo]JSONs)",
    )
    parser.add_argument(
        "--eps",
        default = 1.0e-12,
           dest = "eps",
           help = "the tolerance of the Vincenty formula iterations",
           type = float,
    )
    parser.add_argument(
        "--exiftool-path",
        default = shutil.which("exiftool"),
           dest = "exiftoolPath",
           help = "the path to the \"exiftool\" binary",
           type = str,
    )
    parser.add_argument(
        "--gifsicle-path",
        default = shutil.which("gifsicle"),
           dest = "gifsiclePath",
           help = "the path to the \"gifsicle\" binary",
           type = str,
    )
    parser.add_argument(
        "--initial-geodesic-convergence",
        default = 1000.0e3,
           dest = "initialGeodesicConv",
           help = "the *initial* Geodesic distance that defines the middle as being converged (in metres)",
           type = float,
    )
    parser.add_argument(
        "--jpegtran-path",
        default = shutil.which("jpegtran"),
           dest = "jpegtranPath",
           help = "the path to the \"jpegtran\" binary",
           type = str,
    )
    parser.add_argument(
        "--nAng",
        default = 361,
           dest = "nAng",
           help = "the number of angles around each circle",
           type = int,
    )
    parser.add_argument(
        "--nDiv",
        default = 256,
           dest = "nDiv",
           help = "the number of divisions when showing the shape of the surface",
           type = int,
    )
    parser.add_argument(
        "--nIter",
        default = 1000000,
           dest = "nIter",
           help = "the maximum number of iterations (particularly the Vincenty formula)",
           type = int,
    )
    parser.add_argument(
        "--nRefine",
        default = 15,
           dest = "nRefine",
           help = "the number of refinements to make (each refinement halves the \"geodesic-convergence\" distance)",
           type = int,
    )
    parser.add_argument(
        "--optipng-path",
        default = shutil.which("optipng"),
           dest = "optipngPath",
           help = "the path to the \"optipng\" binary",
           type = str,
    )
    parser.add_argument(
        "--timeout",
        default = 60.0,
           help = "the timeout for any requests/subprocess calls (in seconds)",
           type = float,
    )
    parser.add_argument(
        "--tolerance",
        default = 1.0e-10,
           dest = "tol",
           help = "the Euclidean distance that defines two points as being the same (in degrees)",
           type = float,
    )
    args = parser.parse_args()

    # **************************************************************************

    # Create short-hand and make output directory ...
    dName = f'{args.absPathToRepo}/tests/{os.path.basename(__file__).removesuffix(".py")}'
    if not os.path.exists(dName):
        os.makedirs(dName)

    # **************************************************************************

    # Load data and convert to NumPy array ...
    with open(
        f"{args.absPathToRepo}/tests/exampleLons.json",
        encoding = "utf-8",
            mode = "rt",
    ) as fObj:
        lons = json.load(fObj)                                                  # [°]
    lons = numpy.array(lons, dtype = numpy.float64)                             # [°]

    # Load data and convert to NumPy array ...
    with open(
        f"{args.absPathToRepo}/tests/exampleLats.json",
        encoding = "utf-8",
            mode = "rt",
    ) as fObj:
        lats = json.load(fObj)                                                  # [°]
    lats = numpy.array(lats, dtype = numpy.float64)                             # [°]

    # Calculate convergence criteria ...
    initialEuclideanConv = args.initialGeodesicConv / pyguymer3.RESOLUTION_OF_EARTH # [°]

    print(f"The resolution of Earth is {0.001 * pyguymer3.RESOLUTION_OF_EARTH:,.3f} km/°.")
    print(f"The *initial* Geodesic convergence criteria is {0.001 * args.initialGeodesicConv:,.1f} km.")
    print(f"The *initial* Euclidean convergence criteria is {initialEuclideanConv:.6f}°.")
    print(f"The *final* Geodesic convergence criteria will be {0.001 * args.initialGeodesicConv / pow(2, args.nRefine - 1):,.3f} km.")
    print(f"The *final* Euclidean convergence criteria will be {initialEuclideanConv / pow(2, args.nRefine - 1):.6f}°.")

    # **************************************************************************

    # Calculate the Euclidean bounding box ...
    midLon1, midLat1, maxDist1 = pyguymer3.geo.find_middle_of_locs(
        lons,
        lats,
               angConv = args.angConv,
        attemptFortran = not args.dontAttemptFortran,
                  conv = None,
                 debug = args.debug,
                   eps = None,
                method = "EuclideanBox",
                midLat = None,
                midLon = None,
                  nAng = None,
                 nIter = None,
               nRefine = None,
                   pad = -1.0,
              useNumPy = False,
              useSciPy = False,
    )                                                                           # [°], [°], [°]
    EuclideanBox = shapely.geometry.point.Point(midLon1, midLat1).buffer(
        maxDist1,
        quad_segs = (args.nAng - 1) // 4,
    )
    print(f"   EuclideanBox: ({midLon1:.6f}°, {midLat1:.6f}°) and {maxDist1:.6f}°.")

    # Calculate the Geodesic bounding box ...
    midLon2, midLat2, maxDist2 = pyguymer3.geo.find_middle_of_locs(
        lons,
        lats,
               angConv = args.angConv,
        attemptFortran = not args.dontAttemptFortran,
                  conv = args.initialGeodesicConv,
                 debug = args.debug,
                   eps = args.eps,
                method = "GeodesicBox",
                midLat = None,
                midLon = None,
                  nAng = args.nAng,
                 nIter = args.nIter,
               nRefine = args.nRefine,
                   pad = -1.0,
              useNumPy = False,
              useSciPy = False,
    )                                                                           # [°], [°], [m]
    GeodesicBox = pyguymer3.geo.buffer(
        shapely.geometry.point.Point(midLon2, midLat2),
        maxDist2,
        attemptFortran = not args.dontAttemptFortran,
                 debug = args.debug,
                   eps = args.eps,
                  fill = -1.0,
                  nAng = args.nAng,
                 nIter = args.nIter,
                  simp = -1.0,
                   tol = args.tol,
    )
    print(f"    GeodesicBox: ({midLon2:.6f}°, {midLat2:.6f}°) and {0.001 * maxDist2:,.1f} km.")

    # Calculate the Euclidean bounding circle ...
    midLon3, midLat3, maxDist3 = pyguymer3.geo.find_middle_of_locs(
        lons,
        lats,
               angConv = args.angConv,
        attemptFortran = not args.dontAttemptFortran,
                  conv = initialEuclideanConv,
                 debug = args.debug,
                   eps = None,
                method = "EuclideanCircle",
                midLat = None,
                midLon = None,
                  nAng = args.nAng,
                 nIter = args.nIter,
               nRefine = args.nRefine,
                   pad = -1.0,
              useNumPy = False,
              useSciPy = False,
    )                                                                           # [°], [°], [°]
    EuclideanCircle = shapely.geometry.point.Point(midLon3, midLat3).buffer(
        maxDist3,
        quad_segs = (args.nAng - 1) // 4,
    )
    print(f"EuclideanCircle: ({midLon3:.6f}°, {midLat3:.6f}°) and {maxDist3:.6f}°.")

    # Calculate the Geodesic bounding circle ...
    midLon4, midLat4, maxDist4 = pyguymer3.geo.find_middle_of_locs(
        lons,
        lats,
               angConv = args.angConv,
        attemptFortran = not args.dontAttemptFortran,
                  conv = args.initialGeodesicConv,
                 debug = args.debug,
                   eps = args.eps,
                method = "GeodesicCircle",
                midLat = None,
                midLon = None,
                  nAng = args.nAng,
                 nIter = args.nIter,
               nRefine = args.nRefine,
                   pad = -1.0,
              useNumPy = False,
              useSciPy = False,
    )                                                                           # [°], [°], [m]
    GeodesicCircle = pyguymer3.geo.buffer(
        shapely.geometry.point.Point(midLon4, midLat4),
        maxDist4,
        attemptFortran = not args.dontAttemptFortran,
                 debug = args.debug,
                   eps = args.eps,
                  fill = -1.0,
                  nAng = args.nAng,
                 nIter = args.nIter,
                  simp = -1.0,
                   tol = args.tol,
    )
    print(f" GeodesicCircle: ({midLon4:.6f}°, {midLat4:.6f}°) and {0.001 * maxDist4:,.1f} km.")

    # **************************************************************************

    print(f"Making \"{dName}/comparison.json\" ...")

    # Populate database ...
    db = {
           "EuclideanBox" : {
             "lon" : round(midLon1, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
             "lat" : round(midLat1, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
            "dist" : round(maxDist1, 6),                                        # NOTE: 0.000001° is approximately 0.111 m.
        },
            "GeodesicBox" : {
             "lon" : round(midLon2, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
             "lat" : round(midLat2, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
            "dist" : round(maxDist2, 1),                                        # NOTE: 0.1 m
        },
        "EuclideanCircle" : {
             "lon" : round(midLon3, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
             "lat" : round(midLat3, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
            "dist" : round(maxDist3, 6),                                        # NOTE: 0.000001° is approximately 0.111 m.
        },
         "GeodesicCircle" : {
             "lon" : round(midLon4, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
             "lat" : round(midLat4, 6),                                         # NOTE: 0.000001° is approximately 0.111 m.
            "dist" : round(maxDist4, 1),                                        # NOTE: 0.1 m
        },
    }

    # Save database ...
    with open(
        f"{dName}/comparison.json",
        encoding = "utf-8",
            mode = "wt",
    ) as fObj:
        json.dump(
            db,
            fObj,
               allow_nan = False,
            ensure_ascii = False,
                  indent = 4,
               sort_keys = True,
        )

    # **************************************************************************

    # Check if the user does not want to make plots ...
    if args.dontMakePlots:
        sys.exit()

    # **************************************************************************

    print(f"Making \"{dName}/comparison.png\" ...")

    # Calculate field-of-view ...
    fov = pyguymer3.geo.buffer(
        shapely.geometry.point.Point(midLon1, midLat1),
        maxDist1 * pyguymer3.RESOLUTION_OF_EARTH,
        attemptFortran = not args.dontAttemptFortran,
                 debug = args.debug,
                   eps = args.eps,
                  fill = -1.0,
                  nAng = args.nAng,
                 nIter = args.nIter,
                  simp = -1.0,
                   tol = args.tol,
    )

    # Create figure ...
    fg = matplotlib.pyplot.figure(
            dpi = 100,                                      # NOTE: Reduce DPI to make test quicker.
        figsize = (4 * 7.2, 2 * 7.2),
    )

    # Create axes ...
    axBot = []
    axTop = []
    for iCol in range(4):
        axBot.append(
            fg.add_subplot(
                2,
                4,
                iCol + 5,
            )
        )
        axTop.append(
            pyguymer3.geo.add_axis(
                fg,
                add_coastlines = False,                     # NOTE: Do not draw coastlines so that changes in GSHHG do not change the image.
                 add_gridlines = True,
                attemptFortran = not args.dontAttemptFortran,
                         debug = args.debug,
                          dist = maxDist1 * pyguymer3.RESOLUTION_OF_EARTH,
                           eps = args.eps,
                           fov = fov,
                         index = iCol + 1,
                           lat = midLat1,
                           lon = midLon1,
                         ncols = 4,
                         nIter = args.nIter,
                         nrows = 2,
                     onlyValid = True,
                        repair = False,
                           tol = args.tol,
            )
        )
        pyguymer3.geo.add_map_background(
            axTop[-1],
              debug = args.debug,
            subName = "large1024px",                        # NOTE: Reduce size to make test quicker.
        )

    # Plot the data ...
    for iCol in range(4):
        axBot[iCol].scatter(
            lons,
            lats,
             color = (0.0, 0.0, 1.0, 1.0),
            zorder = 5.0,
        )
        axTop[iCol].scatter(
            lons,
            lats,
                color = (0.0, 0.0, 1.0, 1.0),
            transform = pyguymer3.GEODETIC,
               zorder = 5.0,
        )

    # Plot the Euclidean bounding box and configure axes ...
    for poly in pyguymer3.geo.extract_polys(
        EuclideanBox,
        onlyValid = True,
           repair = False,
    ):
        axBot[0].plot(
            numpy.array(poly.exterior.coords)[:, 0],
            numpy.array(poly.exterior.coords)[:, 1],
                color = (1.0, 0.0, 0.0, 1.0),
            linestyle = "solid",
            linewidth = 1.0,
        )
    axTop[0].add_geometries(
        pyguymer3.geo.extract_polys(
            EuclideanBox,
            onlyValid = True,
               repair = False,
        ),
        pyguymer3.GEODETIC,
        edgecolor = (1.0, 0.0, 0.0, 1.0),
        facecolor = (1.0, 0.0, 0.0, 0.5),
        linestyle = "solid",
        linewidth = 1.0,
    )
    axBot[0].set_title(f"EuclideanBox: ({midLon1:.6f}°, {midLat1:.6f}°) and {maxDist1:.6f}°.")
    axTop[0].set_title(f"EuclideanBox: ({midLon1:.6f}°, {midLat1:.6f}°) and {maxDist1:.6f}°.")

    # Plot the Geodesic bounding box and configure axes ...
    for poly in pyguymer3.geo.extract_polys(
        GeodesicBox,
        onlyValid = True,
           repair = False,
    ):
        axBot[1].plot(
            numpy.array(poly.exterior.coords)[:, 0],
            numpy.array(poly.exterior.coords)[:, 1],
                color = (1.0, 0.0, 0.0, 1.0),
            linestyle = "solid",
            linewidth = 1.0,
        )
    axTop[1].add_geometries(
        pyguymer3.geo.extract_polys(
            GeodesicBox,
            onlyValid = True,
               repair = False,
        ),
        pyguymer3.GEODETIC,
        edgecolor = (1.0, 0.0, 0.0, 1.0),
        facecolor = (1.0, 0.0, 0.0, 0.5),
        linestyle = "solid",
        linewidth = 1.0,
    )
    axBot[1].set_title(f"GeodesicBox: ({midLon2:.6f}°, {midLat2:.6f}°) and {0.001 * maxDist2:,.1f} km.")
    axTop[1].set_title(f"GeodesicBox: ({midLon2:.6f}°, {midLat2:.6f}°) and {0.001 * maxDist2:,.1f} km.")

    # Plot the Euclidean bounding circle and configure axes ...
    for poly in pyguymer3.geo.extract_polys(
        EuclideanCircle,
        onlyValid = True,
           repair = False,
    ):
        axBot[2].plot(
            numpy.array(poly.exterior.coords)[:, 0],
            numpy.array(poly.exterior.coords)[:, 1],
                color = (1.0, 0.0, 0.0, 1.0),
            linestyle = "solid",
            linewidth = 1.0,
        )
    axTop[2].add_geometries(
        pyguymer3.geo.extract_polys(
            EuclideanCircle,
            onlyValid = True,
               repair = False,
        ),
        pyguymer3.GEODETIC,
        edgecolor = (1.0, 0.0, 0.0, 1.0),
        facecolor = (1.0, 0.0, 0.0, 0.5),
        linestyle = "solid",
        linewidth = 1.0,
    )
    axBot[2].set_title(f"EuclideanCircle: ({midLon3:.6f}°, {midLat3:.6f}°) and {maxDist3:.6f}°.")
    axTop[2].set_title(f"EuclideanCircle: ({midLon3:.6f}°, {midLat3:.6f}°) and {maxDist3:.6f}°.")

    # Plot the Geodesic bounding circle and configure axes ...
    for poly in pyguymer3.geo.extract_polys(
        GeodesicCircle,
        onlyValid = True,
           repair = False,
    ):
        axBot[3].plot(
            numpy.array(poly.exterior.coords)[:, 0],
            numpy.array(poly.exterior.coords)[:, 1],
                color = (1.0, 0.0, 0.0, 1.0),
            linestyle = "solid",
            linewidth = 1.0,
        )
    axTop[3].add_geometries(
        pyguymer3.geo.extract_polys(
            GeodesicCircle,
            onlyValid = True,
               repair = False,
        ),
        pyguymer3.GEODETIC,
        edgecolor = (1.0, 0.0, 0.0, 1.0),
        facecolor = (1.0, 0.0, 0.0, 0.5),
        linestyle = "solid",
        linewidth = 1.0,
    )
    axBot[3].set_title(f"GeodesicCircle: ({midLon4:.6f}°, {midLat4:.6f}°) and {0.001 * maxDist4:,.1f} km.")
    axTop[3].set_title(f"GeodesicCircle: ({midLon4:.6f}°, {midLat4:.6f}°) and {0.001 * maxDist4:,.1f} km.")

    # Configure axes ...
    for iCol in range(4):
        axBot[iCol].grid()
        axBot[iCol].set_aspect("equal")
        axBot[iCol].set_xlabel("Longitude [°]")
        axBot[iCol].set_xlim(138.0, 180.0)
        axBot[iCol].set_xticks(range(138, 182, 2))
        axBot[iCol].set_ylabel("Latitude [°]")
        axBot[iCol].set_ylim(-52.0, -10.0)
        axBot[iCol].set_yticks(range(-52, -8, 2))

    # Configure figure ...
    fg.suptitle("Photos From My Holiday")
    fg.tight_layout()

    # Start a context manager for warnings ...
    with warnings.catch_warnings():
        # Hide "ignore" level warnings ...
        warnings.simplefilter("ignore")

        # Save figure ...
        fg.savefig(f"{dName}/comparison.png")
        matplotlib.pyplot.close(fg)

    # Optimise PNG ...
    pyguymer3.image.optimise_image(
        f"{dName}/comparison.png",
           chunksize = args.chunksize,
               debug = args.debug,
        exiftoolPath = args.exiftoolPath,
        gifsiclePath = args.gifsiclePath,
        jpegtranPath = args.jpegtranPath,
         optipngPath = args.optipngPath,
               strip = True,
             timeout = args.timeout,
    )

    # **************************************************************************

    # Find the extent of the Euclidean bounding box of all four methods (with
    # some padding) ...
    minLon =  180.0                                                             # [°]
    maxLon = -180.0                                                             # [°]
    minLat =   90.0                                                             # [°]
    maxLat =  -90.0                                                             # [°]
    for method, info in db.items():
        minLon = min(minLon, info["lon"])                                       # [°]
        maxLon = max(maxLon, info["lon"])                                       # [°]
        minLat = min(minLat, info["lat"])                                       # [°]
        maxLat = max(maxLat, info["lat"])                                       # [°]
    minLon -= 0.05 * initialEuclideanConv                                       # [°]
    maxLon += 0.05 * initialEuclideanConv                                       # [°]
    minLat -= 0.05 * initialEuclideanConv                                       # [°]
    maxLat += 0.05 * initialEuclideanConv                                       # [°]

    # Calculate the ranges and the minimum range ...
    lonRange = maxLon - minLon                                                  # [°]
    latRange = maxLat - minLat                                                  # [°]
    maxRange = max(lonRange, latRange)                                          # [°]

    # Create some axes to survey the bounding box ...
    # NOTE: Make the fence panels the same Euclidean size in both axes.
    lonsDiv = numpy.linspace(
        minLon,
        maxLon,
        dtype = numpy.float64,
          num = 1 + round(args.nDiv * lonRange / maxRange),
    )                                                                           # [°]
    latsDiv = numpy.linspace(
        minLat,
        maxLat,
        dtype = numpy.float64,
          num = 1 + round(args.nDiv * latRange / maxRange),
    )                                                                           # [°]

    # Find the maximum Geodesic distance over the bounding box and convert to
    # useful units ...
    maxDist = numpy.zeros((latsDiv.size, lonsDiv.size), dtype = numpy.float64)  # [m]
    for iLon in range(lonsDiv.size):
        for iLat in range(latsDiv.size):
            maxDist[iLat, iLon] = pyguymer3.geo.max_dist(
                lons,
                lats,
                lonsDiv[iLon],
                latsDiv[iLat],
                attemptFortran = not args.dontAttemptFortran,
                         debug = args.debug,
                           eps = args.eps,
                         nIter = args.nIter,
                         space = "GeodesicSpace",
            )                                                                   # [m]
    maxDist *= 0.001                                                            # [km]

    # **************************************************************************

    print(f"Making \"{dName}/locations.png\" ...")

    # Create figure ...
    fg = matplotlib.pyplot.figure(
            dpi = 100,                                      # NOTE: Reduce DPI to make test quicker.
        figsize = (12.8, 7.2),
    )

    # Create axis ...
    ax = fg.add_subplot()

    # Plot data ...
    im = ax.pcolormesh(
        lonsDiv,
        latsDiv,
        maxDist,
           cmap = "turbo",
        shading = "nearest",
         zorder = 1.0,
    )
    ax.contour(
        lonsDiv,
        latsDiv,
        maxDist,
        colors = "white",
        levels = numpy.linspace(
            maxDist.min() +  2.0,
            maxDist.min() + 20.0,
            num = 10,
        ),
        zorder = 1.5,
    )

    # Plot locations ...
    for method, info in db.items():
        if "Geodesic" in method:
            label = f'{method}\n{0.001 * info["dist"]:,.1f} km'
        else:
            label = f'{method}\n{info["dist"]:.6f}°'
        x = info["lon"]                                                         # [°]
        if x > 0.5 * (minLon + maxLon):
            x -= 0.2 * initialEuclideanConv                                     # [°]
        else:
            x += 0.2 * initialEuclideanConv                                     # [°]
        y = info["lat"]                                                         # [°]
        if "Geodesic" in method:
            y -= 0.05 * initialEuclideanConv                                    # [°]
        else:
            y += 0.05 * initialEuclideanConv                                    # [°]
        ax.annotate(
            label,
            (info["lon"], info["lat"]),
                    arrowprops = {
                "edgecolor" : "black",
                "facecolor" : "white",
                "linewidth" : 1.0,
            },
                          bbox = {
                "edgecolor" : "black",
                "facecolor" : "white",
                "linewidth" : 1.0,
            },
                          color = "black",
            horizontalalignment = "center",
              verticalalignment = "center",
                         xytext = (x, y),
                         zorder = 2.0,
        )
        ax.scatter(
            [info["lon"]],
            [info["lat"]],
            edgecolor = "black",
            facecolor = "gold",
            linewidth = 1.0,
               marker = "*",
                    s = 100.0,
               zorder = 2.5,
        )

    # Add colour bar ...
    cb = fg.colorbar(
        im,
                 ax = ax,
        orientation = "vertical",
    )

    # Configure colour bar ...
    cb.set_label("Geodesic Distance [km]")

    # Configure axis ...
    # NOTE: Setting the ticks clobbers the limits, so the limits must be set
    #       afterwards.
    ax.set_xticks(numpy.linspace(-180.0, +180.0, num = 3601))
    ax.set_yticks(numpy.linspace( -90.0,  +90.0, num = 1801))
    ax.grid()
    ax.set_aspect("equal")
    ax.set_title("How Different Are The Methods?")
    ax.set_xlabel("Longitude [°]")
    ax.set_xlim(minLon, maxLon)
    ax.set_ylabel("Latitude [°]")
    ax.set_ylim(minLat, maxLat)

    # Configure figure ...
    fg.tight_layout()

    # Save figure ...
    fg.savefig(f"{dName}/locations.png")
    matplotlib.pyplot.close(fg)

    # Optimise PNG ...
    pyguymer3.image.optimise_image(
        f"{dName}/locations.png",
           chunksize = args.chunksize,
               debug = args.debug,
        exiftoolPath = args.exiftoolPath,
        gifsiclePath = args.gifsiclePath,
        jpegtranPath = args.jpegtranPath,
         optipngPath = args.optipngPath,
               strip = True,
             timeout = args.timeout,
    )
