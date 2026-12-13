#!/usr/bin/env python3

# Import standard modules ...
import json
import math
import os
import platform
import re
import shutil
import unittest

# Import special modules ...
try:
    import geojson
except:
    raise Exception("\"geojson\" is not installed; run \"pip install --user geojson\"") from None
try:
    import lxml
    import lxml.etree
except:
    raise Exception("\"lxml\" is not installed; run \"pip install --user lxml\"") from None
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
    import pyguymer3.media
    import pyguymer3.openstreetmap
    import pyguymer3.osterrain
except:
    raise Exception("\"pyguymer3\" is not installed; run \"pip install --user PyGuymer3\"") from None

# Define a test case ...
class MyTestCase(unittest.TestCase):
    """
    Test the module "pyguymer3"
    """

    # Define constants from the environment ...
    # NOTE: As of 24/May/2026, on my MacBook Pro this is the output:
    #           % python3.13 -m unittest --failfast unitTests.py
    #           .......s.s......................s
    #           ----------------------------------------------------------------------
    #           Ran 33 tests in 2.668s
    #
    #           OK (skipped=3)
    #           % ALLTESTS=1234 python3.13 -m unittest --failfast unitTests.py
    #           ................................
    #           ----------------------------------------------------------------------
    #           Ran 32 tests in 4257.979s
    #
    #           OK
    #       Yes, you read that right: 1h 10m 58s to run all the unit tests!
    allTests = bool("ALLTESTS" in os.environ)
    compareOutput = bool("RUNNER_TEMP" in os.environ)
    debug = bool("DEBUG" in os.environ)
    eps = 1.0e-12
    ffmpegPath = shutil.which("ffmpeg7") if platform.system() == "Darwin" else shutil.which("ffmpeg")
    ffprobePath = shutil.which("ffprobe7") if platform.system() == "Darwin" else shutil.which("ffprobe")
    nAng = 361                                                                  # [#]
    nIter = 1000000                                                             # [#]
    rng = numpy.random.default_rng()
    timeout = 60.0                                                              # [s]
    tol = 1.0e-10                                                               # [°]

    # Define a test ...
    def test_convertBytesToPrettyBytes(self):
        """
        Test the function "pyguymer3.convert_bytes_to_pretty_bytes()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.convert_bytes_to_pretty_bytes(16.0 * 1024.0 * 1024.0),
            (16.0, "MiB"),
        )

    # Define a test ...
    def test_convertPrettyBytesToBytes(self):
        """
        Test the function "pyguymer3.convert_pretty_bytes_to_bytes()"
        """

        # Assert result ...
        self.assertEqual(
            pyguymer3.convert_pretty_bytes_to_bytes("16.0 MiB"),
            16.0 * 1024.0 * 1024.0,
        )

    # Define a test ...
    def test_convertSecondsToPrettyTime(self):
        """
        Test the function "pyguymer3.convert_seconds_to_pretty_time()"
        """

        # Assert result ...
        self.assertEqual(
            pyguymer3.convert_seconds_to_pretty_time(7326.311),
            "2h 2m 6.3s",
        )

    # Define a test ...
    def test_elem2dict(self):
        """
        Test the function "pyguymer3.elem2dict()" and "pyguymer3.sha256()"
        """

        # Load input data as binary and parse it as XML ...
        with open(
            "tests/feed.atom",
            mode = "rb",
        ) as fObj:
            src = fObj.read()
        xmlElem = lxml.etree.XML(src)

        # Convert the XML element to a Python dictionary and save it as a JSON ...
        pyDict = pyguymer3.elem2dict(
            xmlElem,
            debug = self.debug,
        )
        with open(
            "feed.json",
            encoding = "utf-8",
                mode = "wt",
        ) as fObj:
            json.dump(
                pyDict,
                fObj,
                   allow_nan = False,
                ensure_ascii = False,
                      indent = 4,
                   sort_keys = True,
            )

        # Assert result ...
        self.assertEqual(
            pyguymer3.sha256("feed.json"),
            pyguymer3.sha256("tests/feed.json"),
        )

        # Clean up ...
        os.remove("feed.json")

    # Define a test ...
    def test_findInstancesOfAFile(self):
        """
        Test the function "pyguymer3.find_instances_of_a_file()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.find_instances_of_a_file(
                "pyguymer3",
                "__init__.py",
                debug = self.debug,
            ),
            [
                "pyguymer3/__init__.py",
                "pyguymer3/f90/__init__.py",
                "pyguymer3/geo/__init__.py",
                "pyguymer3/geo/bufferSrc/__init__.py",
                "pyguymer3/geo/checkSrc/__init__.py",
                "pyguymer3/geo/cleanSrc/__init__.py",
                "pyguymer3/geo/en2llSrc/__init__.py",
                "pyguymer3/geo/fillinSrc/__init__.py",
                "pyguymer3/geo/find_middle_of_locsSrc/__init__.py",
                "pyguymer3/geo/ll2enSrc/__init__.py",
                "pyguymer3/geo/ll2merSrc/__init__.py",
                "pyguymer3/geo/max_distSrc/__init__.py",
                "pyguymer3/geo/mer2llSrc/__init__.py",
                "pyguymer3/geo/min_distSrc/__init__.py",
                "pyguymer3/image/DNG/__init__.py",
                "pyguymer3/image/__init__.py",
                "pyguymer3/image/makePngSrc/__init__.py",
                "pyguymer3/media/CLPI/__init__.py",
                "pyguymer3/media/MPLS/__init__.py",
                "pyguymer3/media/__init__.py",
                "pyguymer3/openstreetmap/__init__.py",
                "pyguymer3/osterrain/__init__.py",
            ],
        )

    # Define a test ...
    def test_findIntegerDivisors(self):
        """
        Test the function "pyguymer3.find_integer_divisors()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.find_integer_divisors(12),
            [2, 3, 4, 6],
        )

    # Define a test ...
    def test_geoBufferArea(self):
        """
        Test the geospatial functions "pyguymer3.geo.buffer()" and
        "pyguymer3.geo.area()"
        """

        # Define buffering distance and calculate the area exactly ...
        dist = 1000.0                                                           # [m]
        exactArea = math.pi * pow(dist, 2)                                      # [m²]

        # Create Point ...
        pnt = shapely.geometry.point.Point(
            -1.0,
            50.5,
        )

        # Buffer Point ...
        buff = pyguymer3.geo.buffer(
            pnt,
            dist,
            debug = self.debug,
              eps = self.eps,
             fill = -1.0,
             nAng = self.nAng,
            nIter = self.nIter,
             simp = -1.0,
              tol = self.tol,
        )

        # Find area ...
        estimArea = pyguymer3.geo.area(
            buff,
              eps = self.eps,
            level = 1,
            nIter = self.nIter,
        )                                                                       # [m²]

        # Assert result ...
        self.assertLessEqual(
            abs(estimArea - exactArea) / exactArea,
            1.0e-4,
        )

    # Define a test ...
    @unittest.skipUnless(allTests, "test takes too long for GitHub Actions")
    def test_geoBufferAreaMatrix(self):
        """
        Test the geospatial functions "pyguymer3.geo.buffer()" and
        "pyguymer3.geo.area()"
        """

        # Define buffering distance and calculate the area exactly ...
        dist = 1000.0                                                           # [m]
        exactArea = math.pi * pow(dist, 2)                                      # [m²]

        # Loop over longitudes ...
        for lon in range(-180, +180, 5):
            # Loop over latitudes ...
            for lat in range(-90, +90, 5):
                # Create Point ...
                pnt = shapely.geometry.point.Point(
                    float(lon) + 2.5,
                    float(lat) + 2.5,
                )

                # Buffer Point ...
                buff = pyguymer3.geo.buffer(
                    pnt,
                    dist,
                    debug = self.debug,
                      eps = self.eps,
                     fill = -1.0,
                     nAng = self.nAng,
                    nIter = self.nIter,
                     simp = -1.0,
                      tol = self.tol,
                )

                # Find area ...
                estimArea = pyguymer3.geo.area(
                    buff,
                      eps = self.eps,
                    level = 1,
                    nIter = self.nIter,
                )                                                               # [m²]

                # Tell "unittest" that we are doing sub-tests ...
                with self.subTest(
                    lon = float(lon) + 2.5,
                    lat = float(lat) + 2.5,
                ):
                    # Assert result ...
                    self.assertLessEqual(
                        abs(estimArea - exactArea) / exactArea,
                        1.0e-4,
                    )

    # Define a test ...
    def test_geoBufferBufferArea(self):
        """
        Test the geospatial functions "pyguymer3.geo.buffer()" and
        "pyguymer3.geo.area()"
        """

        # Define buffering distance and calculate the area exactly ...
        dist = 1000.0                                                           # [m]
        exactArea = math.pi * pow(2.0 * dist, 2)                                # [m²]

        # Create Point ...
        pnt = shapely.geometry.point.Point(
            -1.0,
            50.5,
        )

        # Buffer Point twice ...
        buff = pyguymer3.geo.buffer(
            pyguymer3.geo.buffer(
                pnt,
                dist,
                debug = self.debug,
                  eps = self.eps,
                 fill = -1.0,
                 nAng = self.nAng,
                nIter = self.nIter,
                 simp = -1.0,
                  tol = self.tol,
            ),
            dist,
            debug = self.debug,
              eps = self.eps,
             fill = -1.0,
             nAng = self.nAng,
            nIter = self.nIter,
             simp = -1.0,
              tol = self.tol,
        )

        # Find area ...
        estimArea = pyguymer3.geo.area(
            buff,
              eps = self.eps,
            level = 1,
            nIter = self.nIter,
        )                                                                       # [m²]

        # Assert result ...
        self.assertLessEqual(
            abs(estimArea - exactArea) / exactArea,
            1.0e-2,
        )

    # Define a test ...
    @unittest.skipUnless(allTests, "test takes too long for GitHub Actions")
    def test_geoBufferBufferAreaMatrix(self):
        """
        Test the geospatial functions "pyguymer3.geo.buffer()" and
        "pyguymer3.geo.area()"
        """

        # Define buffering distance and calculate the area exactly ...
        dist = 1000.0                                                           # [m]
        exactArea = math.pi * pow(2.0 * dist, 2)                                # [m²]

        # Loop over longitudes ...
        for lon in range(-180, +180, 5):
            # Loop over latitudes ...
            for lat in range(-90, +90, 5):
                # Create Point ...
                pnt = shapely.geometry.point.Point(
                    float(lon) + 2.5,
                    float(lat) + 2.5,
                )

                # Buffer Point twice ...
                buff = pyguymer3.geo.buffer(
                    pyguymer3.geo.buffer(
                        pnt,
                        dist,
                        debug = self.debug,
                          eps = self.eps,
                         fill = -1.0,
                         nAng = self.nAng,
                        nIter = self.nIter,
                         simp = -1.0,
                          tol = self.tol,
                    ),
                    dist,
                    debug = self.debug,
                      eps = self.eps,
                     fill = -1.0,
                     nAng = self.nAng,
                    nIter = self.nIter,
                     simp = -1.0,
                      tol = self.tol,
                )

                # Find area ...
                estimArea = pyguymer3.geo.area(
                    buff,
                      eps = self.eps,
                    level = 1,
                    nIter = self.nIter,
                )                                                               # [m²]

                # Tell "unittest" that we are doing sub-tests ...
                with self.subTest(
                    lon = float(lon) + 2.5,
                    lat = float(lat) + 2.5,
                ):
                    # Assert result ...
                    self.assertLessEqual(
                        abs(estimArea - exactArea) / exactArea,
                        1.0e-2,
                    )

    # Define a test ...
    def test_geoFillin(self):
        """
        Test the geospatial function "pyguymer3.geo.fillin()"
        """

        # Define rings ...
        rings = [
            [
                (  0.0,  44.0),
                ( 44.0,   0.0),
                (  0.0, -44.0),
                (-44.0,   0.0),
                (  0.0,  44.0),
            ],
            [
                (90.0 +   0.0,  44.0),
                (90.0 +  44.0,   0.0),
                (90.0 +   0.0, -44.0),
                (90.0 + -44.0,   0.0),
                (90.0 +   0.0,  44.0),
            ],
            [
                (  0.0, 45.0 +  44.0),
                ( 44.0, 45.0 +   0.0),
                (  0.0, 45.0 + -44.0),
                (-44.0, 45.0 +   0.0),
                (  0.0, 45.0 +  44.0),
            ],
            [
                (90.0 +   0.0, 45.0 +  44.0),
                (90.0 +  44.0, 45.0 +   0.0),
                (90.0 +   0.0, 45.0 + -44.0),
                (90.0 + -44.0, 45.0 +   0.0),
                (90.0 +   0.0, 45.0 +  44.0),
            ],
        ]

        # Loop over rings ...
        for iRing, ring in enumerate(rings):
            # Convert list of points to a LinearRing ...
            sparseRing = shapely.geometry.polygon.LinearRing(ring)

            # Load GeoJSONs ...
            with open(
                f"tests/fillin/fillin{iRing:d}Euclidean.geojson",
                encoding = "utf-8",
                    mode = "rt",
            ) as fObj:
                savedRing1 = shapely.geometry.shape(geojson.load(fObj))
            with open(
                f"tests/fillin/fillin{iRing:d}Geodesic.geojson",
                encoding = "utf-8",
                    mode = "rt",
            ) as fObj:
                savedRing2 = shapely.geometry.shape(geojson.load(fObj))

            # Fill in ring in Euclidean space ...
            calculatedRing1 = pyguymer3.geo.fillin(
                sparseRing,
                1.0,
                    debug = self.debug,
                      eps = self.eps,
                fillSpace = "EuclideanSpace",
                    nIter = self.nIter,
                      tol = self.tol,
            )

            # Fill in ring in Geodesic space ...
            calculatedRing2 = pyguymer3.geo.fillin(
                sparseRing,
                10000.0,
                    debug = self.debug,
                      eps = self.eps,
                fillSpace = "GeodesicSpace",
                    nIter = self.nIter,
                      tol = self.tol,
            )

            # Extract the coordinates from the rings ...
            savedCoords1 = numpy.array(savedRing1.coords)                       # [°]
            savedCoords2 = numpy.array(savedRing2.coords)                       # [°]
            calculatedCoords1 = numpy.array(calculatedRing1.coords)             # [°]
            calculatedCoords2 = numpy.array(calculatedRing2.coords)             # [°]

            # Tell "unittest" that we are doing sub-tests ...
            with self.subTest(
                iRing = iRing,
            ):
                # Assert results ...
                # NOTE: This is comparing the sum of all of the Euclidean
                #       distances between each point, i.e., the Euclidean length
                #       of the ring.
                self.assertAlmostEqual(
                    numpy.hypot(
                        numpy.diff(calculatedCoords1[:, 0]),
                        numpy.diff(calculatedCoords1[:, 1]),
                    ).sum(),
                    numpy.hypot(
                        numpy.diff(savedCoords1[:, 0]),
                        numpy.diff(savedCoords1[:, 1]),
                    ).sum(),
                    places = 3,
                )
                self.assertAlmostEqual(
                    numpy.hypot(
                        numpy.diff(calculatedCoords2[:, 0]),
                        numpy.diff(calculatedCoords2[:, 1]),
                    ).sum(),
                    numpy.hypot(
                        numpy.diff(savedCoords2[:, 0]),
                        numpy.diff(savedCoords2[:, 1]),
                    ).sum(),
                    places = 3,
                )

    # Define a test ...
    def test_geoGreatCircleMatrix(self):
        """
        Test the geospatial functions
        "pyguymer3.geo.find_middle_of_great_circle()",
        "pyguymer3.geo.find_point_on_great_circle()" and
        "pyguymer3.geo.great_circle()"
        """

        # Define pairs of coordinates ...
        coords1 = [
            ( -90.0, +15.0),                                                    # [°], [°]
            (  +1.0, +50.7),                                                    # [°], [°]
            (-122.4, +37.6),                                                    # [°], [°]
            ( +91.0, +15.0),                                                    # [°], [°]
        ]
        coords2 = [
            ( +90.0, +15.0),                                                    # [°], [°]
            (-178.0, -88.0),                                                    # [°], [°]
            (+140.4, +35.8),                                                    # [°], [°]
            ( -91.0, +15.0),                                                    # [°], [°]
        ]

        # Define number of points ...
        npoints = [3, 4, 8, 16, 1000]                                           # [#]

        # Loop over tests ...
        for iCoord, (coord1, coord2) in enumerate(
            zip(
                coords1,
                coords2,
                strict = True,
            )
        ):
            # Tell "unittest" that we are doing sub-tests ...
            with self.subTest(
                iCoord = iCoord,
            ):
                # Assert result ...
                # NOTE: This is comparing the Euclidean distance from (0°, 0°).
                self.assertAlmostEqual(
                    numpy.hypot(
                        *pyguymer3.geo.find_middle_of_great_circle(
                            coord1[0],
                            coord1[1],
                            coord2[0],
                            coord2[1],
                        )
                    ),
                    numpy.hypot(
                        *pyguymer3.geo.find_point_on_great_circle(
                            0.5,
                            coord1[0],
                            coord1[1],
                            coord2[0],
                            coord2[1],
                        )
                    ),
                )

            # Loop over number of points ...
            for iPoint, npoint in enumerate(npoints):
                # Load GeoJSON ...
                with open(
                    f"tests/greatCircle/greatCircle{iCoord:d}_{iPoint:d}.geojson",
                    encoding = "utf-8",
                        mode = "rt",
                ) as fObj:
                    savedCircle = shapely.geometry.shape(geojson.load(fObj))

                # Find the great circle ...
                calculatedCircle = pyguymer3.geo.great_circle(
                    coord1[0],
                    coord1[1],
                    coord2[0],
                    coord2[1],
                      debug = self.debug,
                        eps = self.eps,
                    maxdist = None,
                      nIter = self.nIter,
                     npoint = npoint,
                )

                # Loop over lines in the great circles ...
                for iLine, (savedLine, calculatedLine) in enumerate(
                    zip(
                        pyguymer3.geo.extract_lines(savedCircle),
                        pyguymer3.geo.extract_lines(calculatedCircle),
                        strict = True,
                    )
                ):
                    # Extract the coordinates from the lines ...
                    savedCoords = numpy.array(savedLine.coords)                 # [°]
                    calculatedCoords = numpy.array(calculatedLine.coords)       # [°]

                    # Tell "unittest" that we are doing sub-tests ...
                    with self.subTest(
                        iCoord = iCoord,
                        iPoint = iPoint,
                         iLine = iLine,
                    ):
                        # Assert result ...
                        # NOTE: This is comparing the sum of all of the
                        #       Euclidean distances between each point, i.e.,
                        #       the Euclidean length of the line.
                        self.assertAlmostEqual(
                            numpy.hypot(
                                numpy.diff(calculatedCoords[:, 0]),
                                numpy.diff(calculatedCoords[:, 1]),
                            ).sum(),
                            numpy.hypot(
                                numpy.diff(savedCoords[:, 0]),
                                numpy.diff(savedCoords[:, 1]),
                            ).sum(),
                            places = 3,
                        )

    # Define a test ...
    def test_imageReturnImageSize(self):
        """
        Test the image function "pyguymer3.image.return_image_size()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.image.return_image_size(
                "tests/saveArrayAsImage/saveArrayAsImage0.png",
                debug = self.debug,
            ),
            (16, 32),
        )

    # Define a test ...
    def test_imageSaveArrayAsImage(self):
        """
        Test the image functions "pyguymer3.image.save_array_as_image()" and
        "pyguymer3.sha256()"
        """

        # Set image size ...
        nx, ny = 16, 32                                                         # [px], [px]

        # Create array ...
        arr = numpy.zeros((ny, nx), dtype = numpy.float64)
        for ix in range(nx):
            for iy in range(ny):
                arr[iy, ix] = 0.5 * float(ix * iy)

        # **********************************************************************

        # Save array as PNGs ...
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage0.png",
              debug = self.debug,
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage1.png",
              debug = self.debug,
              scale = True,
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage2.png",
              debug = self.debug,
             pc_bot = 5.0,
             pc_top = 5.0,
              scale = True,
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage3.png",
                 ct = "turbo",
              debug = self.debug,
             pc_bot = 5.0,
             pc_top = 5.0,
              scale = True,
            timeout = self.timeout,
        )

        # Loop over output ...
        for png in [
            "saveArrayAsImage0.png",
            "saveArrayAsImage1.png",
            "saveArrayAsImage2.png",
            "saveArrayAsImage3.png",
        ]:
            # Tell "unittest" that we are doing sub-tests ...
            with self.subTest(
                png = png,
            ):
                # Assert result ...
                self.assertEqual(
                    pyguymer3.sha256(png),
                    pyguymer3.sha256(f"tests/saveArrayAsImage/{png}"),
                )

                # Clean up ...
                os.remove(png)

        # **********************************************************************

        # Save array as PPMs ...
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage0.ppm",
              debug = self.debug,
               form = "ppm",
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage1.ppm",
              debug = self.debug,
               form = "ppm",
              scale = True,
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage2.ppm",
              debug = self.debug,
               form = "ppm",
             pc_bot = 5.0,
             pc_top = 5.0,
              scale = True,
            timeout = self.timeout,
        )
        pyguymer3.image.save_array_as_image(
            arr,
            "saveArrayAsImage3.ppm",
                 ct = "turbo",
              debug = self.debug,
               form = "ppm",
             pc_bot = 5.0,
             pc_top = 5.0,
              scale = True,
            timeout = self.timeout,
        )

        # Loop over output ...
        for ppm in [
            "saveArrayAsImage0.ppm",
            "saveArrayAsImage1.ppm",
            "saveArrayAsImage2.ppm",
            "saveArrayAsImage3.ppm",
        ]:
            # Tell "unittest" that we are doing sub-tests ...
            with self.subTest(
                ppm = ppm,
            ):
                # Assert result ...
                self.assertEqual(
                    pyguymer3.sha256(ppm),
                    pyguymer3.sha256(f"tests/saveArrayAsImage/{ppm}"),
                )

                # Clean up ...
                os.remove(ppm)

    # Define a test ...
    def test_interpolate(self):
        """
        Test the function "pyguymer3.interpolate()"
        """

        # Assert result ...
        self.assertEqual(
            pyguymer3.interpolate(1.0, 3.0, 2.0, 4.0, 2.0),
            3.0,
        )

    # Define a test ...
    def test_intersection(self):
        """
        Test the function "pyguymer3.intersection()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.intersection(
                (1.0, 3.0),
                (3.0, 1.0),
                (1.0, 1.0),
                (3.0, 3.0),
            ).tolist(),
            [2.0, 2.0],
        )

    # Define a test ...
    def test_makePathSafe(self):
        """
        Test the function "pyguymer3.make_path_safe()"
        """

        # Assert results ...
        self.assertEqual(
            pyguymer3.make_path_safe(".what do you think of this path?", allowHidden = True),
            ".what do you think of this path",
        )
        self.assertEqual(
            pyguymer3.make_path_safe(".what do you think of this path?", allowHidden = False),
            "what do you think of this path",
        )
        self.assertEqual(
            pyguymer3.make_path_safe("yyyy-mm-dd - Reykjavík - iPhone"),
            "yyyy-mm-dd - Reykjavík - iPhone",
        )

    # Define a test ...
    def test_media(self):
        """
        Test the media functions "pyguymer3.media.return_MP4_audio_profile()",
        "pyguymer3.media.return_MP4_video_level()",
        "pyguymer3.media.return_MP4_video_profile()",
        "pyguymer3.media.return_audio_bit_rate()",
        "pyguymer3.media.return_audio_channels()",
        "pyguymer3.media.return_audio_format()",
        "pyguymer3.media.return_audio_sample_rate()",
        "pyguymer3.media.return_media_bit_rate()",
        "pyguymer3.media.return_media_duration()",
        "pyguymer3.media.return_media_format()",
        "pyguymer3.media.return_video_bit_depth()",
        "pyguymer3.media.return_video_bit_rate()",
        "pyguymer3.media.return_video_crop_parameters()",
        "pyguymer3.media.return_video_display_aspect_ratio()",
        "pyguymer3.media.return_video_format()",
        "pyguymer3.media.return_video_frame_rate()",
        "pyguymer3.media.return_video_height()",
        "pyguymer3.media.return_video_pixel_aspect_ratio()",
        "pyguymer3.media.return_video_ratios()",
        "pyguymer3.media.return_video_rotation()",
        "pyguymer3.media.return_video_size()",
        "pyguymer3.media.return_video_source_aspect_ratio()" and
        "pyguymer3.media.return_video_width()"

        It appears that different builds of "ffprobe" round the bit-rate
        differently. I have just had this amazing error from GitHub:

        Traceback (most recent call last):
        File "/home/runner/work/PyGuymer3/PyGuymer3/main/unitTests.py", line 606, in test_media
            self.assertEqual(
            ~~~~~~~~~~~~~~~~^
                pyguymer3.media.return_media_bit_rate("tests/bigBuckBunny.mp4"),
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
                533985,
                ^^^^^^^
            )
            ^
        AssertionError: 533986 != 533985

        """

        # Assert results ...
        # NOTE: For some reason "ffprobe" is not returning a bit rate for the
        #       audio stream in the FLAC file.
        # self.assertAlmostEqual(
        #     pyguymer3.media.return_audio_bit_rate(
        #         "tests/bigBuckBunny.flac",
        #               debug = self.debug,
        #         ffprobePath = self.ffprobePath,
        #             timeout = self.timeout,
        #     ),
        #     69631,
        #     delta = 1,
        # )
        self.assertEqual(
            pyguymer3.media.return_audio_channels(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            1,
        )
        self.assertEqual(
            pyguymer3.media.return_audio_format(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "FLAC",
        )
        self.assertEqual(
            pyguymer3.media.return_audio_sample_rate(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            48000,
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_media_bit_rate(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            510272,
            delta = 1,
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_media_duration(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            634.155,
            delta = 1.0 / 60.0,         # The original video was 60 fps
        )
        self.assertEqual(
            pyguymer3.media.return_media_format(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "FLAC",
        )

        # Assert results ...
        self.assertEqual(
            pyguymer3.media.return_MP4_audio_profile(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "LC",
        )
        self.assertEqual(
            pyguymer3.media.return_MP4_video_level(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            40,
        )
        self.assertEqual(
            pyguymer3.media.return_MP4_video_profile(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "High",
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_audio_bit_rate(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            69631,
            delta = 1,
        )
        self.assertEqual(
            pyguymer3.media.return_audio_channels(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            1,
        )
        self.assertEqual(
            pyguymer3.media.return_audio_format(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "AAC",
        )
        self.assertEqual(
            pyguymer3.media.return_audio_sample_rate(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            48000,
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_media_bit_rate(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            533985,
            delta = 1,
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_media_duration(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            634.567,
            delta = 1.0 / 60.0,         # The original video was 60 fps
        )
        self.assertEqual(
            pyguymer3.media.return_media_format(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "MP4 (ISO/IEC 14496-12)",
        )
        self.assertEqual(
            pyguymer3.media.return_video_bit_depth(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            8,
        )
        self.assertAlmostEqual(
            pyguymer3.media.return_video_bit_rate(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            452617,
            delta = 1,
        )
        self.assertSequenceEqual(
            pyguymer3.media.return_video_crop_parameters(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                 ffmpegPath = self.ffmpegPath,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            (0, 2, 320, 176, "320:176:0:2"),
        )
        self.assertEqual(
            pyguymer3.media.return_video_display_aspect_ratio(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "16:9",
        )
        self.assertEqual(
            pyguymer3.media.return_video_format(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "H.264",
        )
        self.assertEqual(
            pyguymer3.media.return_video_frame_rate(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            60.0,
        )
        self.assertEqual(
            pyguymer3.media.return_video_height(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            180,
        )
        self.assertEqual(
            pyguymer3.media.return_video_pixel_aspect_ratio(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "1:1",
        )
        self.assertSequenceEqual(
            pyguymer3.media.return_video_ratios(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            ("16:9", "1:1", "16:9"),
        )
        self.assertEqual(
            pyguymer3.media.return_video_rotation(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            0,
        )
        self.assertSequenceEqual(
            pyguymer3.media.return_video_size(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            (320, 180),
        )
        self.assertEqual(
            pyguymer3.media.return_video_source_aspect_ratio(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            "16:9",
        )
        self.assertEqual(
            pyguymer3.media.return_video_width(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
            320,
        )

    # Define a test ...
    def test_mediaDoesMediaHaveAudio(self):
        """
        Test the media function "pyguymer3.media.does_media_have_audio()"
        """

        # Assert results ...
        self.assertTrue(
            pyguymer3.media.does_media_have_audio(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )
        self.assertTrue(
            pyguymer3.media.does_media_have_audio(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )

    # Define a test ...
    def test_mediaDoesMediaHaveRtpHints(self):
        """
        Test the media function "pyguymer3.media.does_media_have_RTP_hints()"
        """

        # Assert results ...
        self.assertFalse(
            pyguymer3.media.does_media_have_RTP_hints(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )
        self.assertFalse(
            pyguymer3.media.does_media_have_RTP_hints(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )

    # Define a test ...
    def test_mediaDoesMediaHaveSubtitle(self):
        """
        Test the media function "pyguymer3.media.does_media_have_subtitle()"
        """

        # Assert results ...
        self.assertFalse(
            pyguymer3.media.does_media_have_subtitle(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )
        self.assertFalse(
            pyguymer3.media.does_media_have_subtitle(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )

    # Define a test ...
    def test_mediaDoesMediaHaveVideo(self):
        """
        Test the media function "pyguymer3.media.does_media_have_video()"
        """

        # Assert results ...
        self.assertFalse(
            pyguymer3.media.does_media_have_video(
                "tests/bigBuckBunny.flac",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )
        self.assertTrue(
            pyguymer3.media.does_media_have_video(
                "tests/bigBuckBunny.mp4",
                      debug = self.debug,
                ffprobePath = self.ffprobePath,
                    timeout = self.timeout,
            ),
        )

    # Define a test ...
    def test_mediaDoesFlacHavePadding(self):
        """
        Test the media function "pyguymer3.media.does_FLAC_have_padding()"
        """

        # Assert result ...
        self.assertFalse(
            pyguymer3.media.does_FLAC_have_padding("tests/bigBuckBunny.flac"),
        )

    # Define a test ...
    def test_mediaDoesMp4HaveFree(self):
        """
        Test the media function "pyguymer3.media.does_MP4_have_free()"
        """

        # Assert result ...
        self.assertFalse(
            pyguymer3.media.does_MP4_have_free("tests/bigBuckBunny.mp4"),
        )

    # Define a test ...
    def test_mediaIsMoovAtBeginningOfMp4(self):
        """
        Test the media function "pyguymer3.media.is_moov_at_beginning_of_MP4()"
        """

        # Assert result ...
        self.assertTrue(
            pyguymer3.media.is_moov_at_beginning_of_MP4("tests/bigBuckBunny.mp4"),
        )

    # Define a test ...
    def test_mediaX264(self):
        """
        Test the media functions "pyguymer3.media.return_x264_crf()",
        "pyguymer3.media.return_x264_level()" and
        "pyguymer3.media.return_x264_profile()"
        """

        # Assert results ...
        self.assertEqual(
            pyguymer3.media.return_x264_crf(1920, 800),
            22.0,
        )
        self.assertEqual(
            pyguymer3.media.return_x264_level(1920, 800),
            "4.0",
        )
        self.assertEqual(
            pyguymer3.media.return_x264_profile(1920, 800),
            "high",
        )

    # Define a test ...
    def test_returnFileList(self):
        """
        Test the function "pyguymer3.return_file_list()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.return_file_list(
                "tests/findMiddleOfLocs",
                         debug = self.debug,
                return_dsstore = False,
            ),
            [
                "tests/findMiddleOfLocs/comparison.json",
                "tests/findMiddleOfLocs/comparison.png",
                "tests/findMiddleOfLocs/locations.png",
            ],
        )

    # Define a test ...
    def test_returnFolderList(self):
        """
        Test the function "pyguymer3.return_folder_list()"
        """

        # Pretend that the scripts in "tests" have been run ...
        os.makedirs("tests/animateBufferPoint", exist_ok = True)
        os.makedirs("tests/animateExpandPoint", exist_ok = True)

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.return_folder_list(
                "tests",
                debug = self.debug,
            ),
            [
                "tests/animateBufferPoint",
                "tests/animateExpandPoint",
                "tests/area",
                "tests/buffer",
                "tests/bufferPoint",
                "tests/fillin",
                "tests/findMiddleOfLocs",
                "tests/greatCircle",
                "tests/makePng",
                "tests/mapGshhgUnderlay",
                "tests/mapNeUnderlay",
                "tests/saveArrayAsImage",
            ],
        )

    # Define a test ...
    def test_shaOfGz(self):
        """
        Test the functions "pyguymer3.gzip()", "pyguymer3.sha256()",
        "pyguymer3.sha256_of_GZ()", "pyguymer3.sha512()" and
        "pyguymer3.sha512_of_GZ()"
        """

        # Assert result ...
        self.assertEqual(
            pyguymer3.sha256("tests/loremIpsum.txt.gz"),
            pyguymer3.sha256_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha512("tests/loremIpsum.txt.gz"),
            pyguymer3.sha512_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha256_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = True),
            "adeb6d5fd288b275b401a9f9d60d47d36d225611702fb5fb70f9235420852e0b",
        )
        self.assertEqual(
            pyguymer3.sha256_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
            "54ae053bb7230a3ec5c95cb0390962830aa4e08f3f407d4befc6c449415d841f",
        )
        self.assertEqual(
            pyguymer3.sha512_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = True),
            "052cffa0ba7d8045d5eaad050cb719ea59dbd96ab318b948f7f9ac24d40a475e14ce03b205e56b6cc66c10255d3ab18c16fc77e4c6d05636912519cb44215b9b",
        )
        self.assertEqual(
            pyguymer3.sha512_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
            "6b8b4cf1af024fb3c403738b7fddfad551e6c75c10d5f889e4578f391ac4418d1cdae414033b88a42353c5c3e44aba52421b3e31b1990c9c28d32172bd716026",
        )

        # Be daring and try to demonstrate the benefits of these functions by
        # making a fresh GZ file which has the same contents but different
        # metadata ...
        # NOTE: The file name cannot change otherwise the compressed file will
        #       change: "pyguymer3.sha256_of_GZ()" currently can only ignore the
        #       modification time not the file name.
        shutil.copy(
            "tests/loremIpsum.txt",
            "loremIpsum.txt",
        )
        pyguymer3.gzip(
            "loremIpsum.txt",
            timeout = self.timeout,
        )
        self.assertNotEqual(
            pyguymer3.sha256_of_GZ("loremIpsum.txt.gz", ignoreModificationTime = False),
            pyguymer3.sha256_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha256_of_GZ("loremIpsum.txt.gz", ignoreModificationTime = True),
            pyguymer3.sha256_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = True),
        )
        self.assertNotEqual(
            pyguymer3.sha512_of_GZ("loremIpsum.txt.gz", ignoreModificationTime = False),
            pyguymer3.sha512_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha512_of_GZ("loremIpsum.txt.gz", ignoreModificationTime = True),
            pyguymer3.sha512_of_GZ("tests/loremIpsum.txt.gz", ignoreModificationTime = True),
        )
        os.remove("loremIpsum.txt.gz")

    # Define a test ...
    def test_shaOfMp4(self):
        """
        Test the functions "pyguymer3.sha256()", "pyguymer3.sha256_of_MP4()",
        "pyguymer3.sha512()" and "pyguymer3.sha512_of_MP4()"
        """

        # Assert results ...
        self.assertEqual(
            pyguymer3.sha256("tests/bigBuckBunny.mp4"),
            pyguymer3.sha256_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha512("tests/bigBuckBunny.mp4"),
            pyguymer3.sha512_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = False),
        )
        self.assertEqual(
            pyguymer3.sha256_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = True),
            "3bf2f25a339896f6440b8b9bd90ba2b32d835620aec6147fd411ed34961c4dda",
        )
        self.assertEqual(
            pyguymer3.sha256_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = False),
            "fe9f981c1c2ff75306bc7c7c9d193e1683af4101221e6a567ba28c66370f1ac1",
        )
        self.assertEqual(
            pyguymer3.sha512_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = True),
            "1bbc3836c4fc0faa611b040582aedfef368daf3f20f095c5c5b1e4b683a9635c81304078ccfcdb9a02cf0bcb4f122a186ee34c61ed46d0814e721cd404aec46a",
        )
        self.assertEqual(
            pyguymer3.sha512_of_MP4("tests/bigBuckBunny.mp4", ignoreModificationTime = False),
            "92fa11caccbe37481ecb61a46693f5cb9cea1d95cb458ad17339153ba057455e4af40f413d79a7121314b338a2ec47874420a635e2caacafbc542a591c584356",
        )

    # Define a test ...
    def test_solveQuadraticEquation(self):
        """
        Test the function "pyguymer3.solve_quadratic_equation()"
        """

        # Assert result ...
        self.assertSequenceEqual(
            pyguymer3.solve_quadratic_equation(
                +0.5,
                -3.0,
                +2.5,
            ),
            (1.0, 5.0),
        )

    # Define a test ...
    def test_stats(self):
        """
        Test the statistical functions "pyguymer3.mean()", "pyguymer3.var()",
        "pyguymer3.stddev()" and "pyguymer3.stderr()"
        """

        # Create datasets ...
        # NOTE: See the "Worked examples" section of https://en.wikipedia.org/wiki/Student's_t-test
        arr1 = numpy.array(
            [
                30.02,
                29.99,
                30.11,
                29.97,
                30.01,
                29.99,
            ],
            dtype = numpy.float64,
        )
        arr2 = numpy.array(
            [
                29.89,
                29.93,
                29.72,
                29.98,
                30.02,
                29.98,
            ],
            dtype = numpy.float64,
        )

        # Assert results ...
        self.assertAlmostEqual(
            pyguymer3.mean(arr1),
            30.015,
        )
        self.assertAlmostEqual(
            pyguymer3.var(arr1),
            2.058333333333355e-3,
        )
        self.assertAlmostEqual(
            pyguymer3.stddev(arr1),
            4.536885862938757e-2,
        )
        self.assertAlmostEqual(
            pyguymer3.stderr(arr1),
            2.028957039137771e-2,
        )
        self.assertAlmostEqual(
            pyguymer3.mean(arr2),
            29.92,
        )
        self.assertAlmostEqual(
            pyguymer3.var(arr2),
            9.700000000000071e-3,
        )
        self.assertAlmostEqual(
            pyguymer3.stddev(arr2),
            9.848857801796140e-2,
        )
        self.assertAlmostEqual(
            pyguymer3.stderr(arr2),
            4.404543109109064e-2,
        )

        # **********************************************************************

        # Create datasets ...
        # NOTE: See the "Numerical example" section of https://en.wikipedia.org/wiki/Simple_linear_regression
        x = numpy.array(
            [
                1.47,
                1.50,
                1.52,
                1.55,
                1.57,
                1.60,
                1.63,
                1.65,
                1.68,
                1.70,
                1.73,
                1.75,
                1.78,
                1.80,
                1.83,
            ],
            dtype = numpy.float64,
        )
        y = numpy.array(
            [
                52.21,
                53.12,
                54.48,
                55.84,
                57.20,
                58.57,
                59.93,
                61.29,
                63.11,
                64.47,
                66.28,
                68.10,
                69.92,
                72.19,
                74.46,
            ],
            dtype = numpy.float64,
        )

        # Assert results ...
        linM, linC = pyguymer3.linearRegression(x, y)
        self.assertAlmostEqual(
            linM,
            +61.272,
            places = 3,
        )
        self.assertAlmostEqual(
            linC,
            -39.062,
            places = 3,
        )

        # **********************************************************************

        # Create datasets with a bit of random noise ...
        m = +0.5
        c = +2.5
        x = numpy.linspace(0.0, 6.0, num = 1000)
        y = m * x + c
        y += self.rng.uniform(low = -0.01, high = +0.01, size = y.size)

        # Assert results ...
        linM, linC = pyguymer3.linearRegression(x, y)
        self.assertAlmostEqual(
            linM,
            m,
            places = 1,
        )
        self.assertAlmostEqual(
            linC,
            c,
            places = 1,
        )

        # **********************************************************************

        # Create datasets with a bit of random noise ...
        a = +0.5
        b = -3.0
        c = +2.5
        x = numpy.linspace(0.0, 6.0, num = 1000)
        y = a * x ** 2 + b * x + c
        y += self.rng.uniform(low = -0.01, high = +0.01, size = y.size)

        # Assert results ...
        quaA, quaB, quaC = pyguymer3.quadraticRegression(x, y)
        self.assertAlmostEqual(
            quaA,
            a,
            places = 1,
        )
        self.assertAlmostEqual(
            quaB,
            b,
            places = 1,
        )
        self.assertAlmostEqual(
            quaC,
            c,
            places = 1,
        )

    # Define a test ...
    @unittest.skipUnless(compareOutput, "test needs generated output")
    def testsOutput(self):
        """
        Test the generated output of scripts in the "tests" folder
        """

        # Create short-hands ...
        patGeojson = re.compile(r"tests/.+/.+\.geojson")
        patJson = re.compile(r"tests/.+/.+\.json")

        # Loop over files in the Git repository ...
        for fNameNull in pyguymer3.git_files(
            os.getcwd(),
            timeout = self.timeout,
        ):
            # Create short-hand ...
            fNameTest = f'{os.environ["RUNNER_TEMP"]}/{fNameNull}'

            # Check if this file is a GeoJSON file in the "tests" folder ...
            if patGeojson.fullmatch(fNameNull):
                # Load Shapes from GeoJSON ...
                with open(
                    fNameNull,
                    encoding = "utf-8",
                        mode = "rt",
                ) as fObj:
                    shapeNull = shapely.geometry.shape(geojson.load(fObj))
                with open(
                    fNameTest,
                    encoding = "utf-8",
                        mode = "rt",
                ) as fObj:
                    shapeTest = shapely.geometry.shape(geojson.load(fObj))

                # Tell "unittest" that we are doing sub-tests ...
                with self.subTest(
                    fName = fNameNull,
                ):
                    # Assert results ...
                    self.assertEqual(
                        type(shapeNull),
                        type(shapeTest),
                    )
                    self.assertTrue(
                        shapeNull.equals(shapeTest),
                    )

            # Check if this file is a JSON file in the "tests" folder ...
            if patJson.fullmatch(fNameNull):
                # Load data from JSON ...
                with open(
                    fNameNull,
                    encoding = "utf-8",
                        mode = "rt",
                ) as fObj:
                    dataNull = json.load(fObj)
                with open(
                    fNameTest,
                    encoding = "utf-8",
                        mode = "rt",
                ) as fObj:
                    dataTest = json.load(fObj)

                # Tell "unittest" that we are doing sub-tests ...
                with self.subTest(
                    fName = fNameNull,
                ):
                    # Assert result ...
                    self.assertEqual(
                        dataNull,
                        dataTest,
                    )

# Use the proper idiom in the main module ...
# NOTE: See https://docs.python.org/3.13/library/multiprocessing.html#the-spawn-and-forkserver-start-methods
if __name__ == "__main__":
    # Run the tests ...
    unittest.main()
