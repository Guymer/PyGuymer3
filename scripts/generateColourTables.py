#!/usr/bin/env python3

# Use the proper idiom in the main module ...
# NOTE: See https://docs.python.org/3.13/library/multiprocessing.html#the-spawn-and-forkserver-start-methods
if __name__ == "__main__":
    # Import standard modules ...
    import argparse
    import json
    import os

    # Import special modules ...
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

    # **************************************************************************

    # Create argument parser and parse the arguments ...
    parser = argparse.ArgumentParser(
           allow_abbrev = False,
            description = "Save the colour tables.",
        formatter_class = argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument(
        "--absolute-path-to-repository",
        default = os.path.dirname(os.path.dirname(__file__)),
           dest = "absPathToRepo",
           help = "the absolute path to the PyGuymer3 repository",
           type = str,
    )
    args = parser.parse_args()

    # **************************************************************************

    # Initialize dictionary ...
    colourTables: dict[str, list[list[int]]] = {}

    # Loop over MatPlotLib colour map names ...
    # NOTE: See https://matplotlib.org/stable/users/explain/colors/colormaps.html
    for name in [
        "viridis",                      # Perceptually uniform sequential colour map.
        "plasma",                       # Perceptually uniform sequential colour map.
        "inferno",                      # Perceptually uniform sequential colour map.
        "magma",                        # Perceptually uniform sequential colour map.
        "cividis",                      # Perceptually uniform sequential colour map.
        "coolwarm",                     # A replacement for "bwr" which has smooth lightness.
        "turbo",                        # A replacement for "jet" which has smooth lightness.
    ]:
        # Check MatPlotLib colour map ...
        assert matplotlib.colormaps[name].N == 256, f"the MatPlotLib colour map \"{name}\" has {matplotlib.colormaps[name].N:d} colours"

        # Initialize list ...
        colourTables[name] = []

        # Loop over levels ...
        for i in range(256):
            # Find colour values ...
            r, g, b, _ = matplotlib.colormaps[name](i, bytes = True)
            assert isinstance(r, numpy.uint8)
            assert isinstance(g, numpy.uint8)
            assert isinstance(b, numpy.uint8)

            # Append values to list ...
            colourTables[name].append(
                [
                    int(r),
                    int(g),
                    int(b),
                ]
            )

    # **************************************************************************

    # Initialize list ...
    # NOTE: This colour map will go from (0,255,0) to (0,0,255).
    colourTables["g2b"] = []

    # Loop over levels ...
    for i in range(256):
        # Find colour values in the range [0, 255] ...
        r = 0
        g = 255 - i
        b = i
        assert isinstance(r, int)
        assert isinstance(g, int)
        assert isinstance(b, int)

        # Append values to list ...
        colourTables["g2b"].append(
            [
                r,
                g,
                b,
            ]
        )

    # **************************************************************************

    # Initialize list ...
    # NOTE: This colour map will go from (255,0,0) to (0,255,0).
    colourTables["r2g"] = []

    # Loop over levels ...
    for i in range(256):
        # Find colour values in the range [0, 255] ...
        r = 255 - i
        g = i
        b = 0
        assert isinstance(r, int)
        assert isinstance(g, int)
        assert isinstance(b, int)

        # Append values to list ...
        colourTables["r2g"].append(
            [
                r,
                g,
                b,
            ]
        )

    # **************************************************************************

    # Initialize list ...
    # NOTE: This colour map will go from (255,0,0) to (255,127,0) to (0,255,0).
    colourTables["r2o2g"] = []

    # Loop over levels ...
    for i in range(256):
        # Find colour values in the range [0, 255] ...
        if i <= 127:
            r = 255
        else:
            r = 255 - 2 * (i - 127) + 1
        g = i
        b = 0
        assert isinstance(r, int)
        assert isinstance(g, int)
        assert isinstance(b, int)

        # Append values to list ...
        colourTables["r2o2g"].append(
            [
                r,
                g,
                b,
            ]
        )

    # **************************************************************************

    # Initialize list ...
    # NOTE: This colour map will go from (0,0,0) to (255,255,255).
    colourTables["grey"] = []

    # Loop over levels ...
    for i in range(256):
        # Find colour values in the range [0, 255] ...
        r = i
        g = i
        b = i
        assert isinstance(r, int)
        assert isinstance(g, int)
        assert isinstance(b, int)

        # Append values to list ...
        colourTables["grey"].append(
            [
                r,
                g,
                b,
            ]
        )

    # **************************************************************************

    # Save colour maps ...
    with open(
        f"{args.absPathToRepo}/pyguymer3/data/json/colourTables.json",
        encoding = "utf-8",
            mode = "wt",
    ) as fObj:
        json.dump(
            colourTables,
            fObj,
               allow_nan = False,
            ensure_ascii = False,
                  indent = 4,
               sort_keys = True,
        )
