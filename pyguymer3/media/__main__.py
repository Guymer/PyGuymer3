#!/usr/bin/env python3

# Use the proper idiom in the main module ...
# NOTE: See https://docs.python.org/3.13/library/multiprocessing.html#the-spawn-and-forkserver-start-methods
if __name__ == "__main__":
    """
    A wrapper to my Python sub-module to allow some of the functions to be
    called.

    Notes
    -----
    Copyright 2017 Thomas Guymer [1]_

    References
    ----------
    .. [1] PyGuymer3, https://github.com/Guymer/PyGuymer3
    """

    # Import standard modules ...
    import argparse
    import platform
    import shutil
    import sys

    # Import sub-functions ...
    from .images2gif import images2gif
    from .images2mp4 import images2mp4
    from .images2pdf import images2pdf
    from .images2webp import images2webp
    from .optimise_FLAC import optimise_FLAC
    from .optimise_MP4 import optimise_MP4
    from .print_FLAC_blocks import print_FLAC_blocks
    from .print_MP4_atoms import print_MP4_atoms

    # **************************************************************************

    # Create argument parser and parse the arguments ...
    parser = argparse.ArgumentParser(
           allow_abbrev = False,
            description = "This is a wrapper to allow users to call some of the functions within \"pyguymer3.media\" without having to write a trivial Python script.",
        formatter_class = argparse.ArgumentDefaultsHelpFormatter,
    )
    parser.add_argument(
        "--chunksize",
        default = 1048576,
           help = "the size of the chunks of any files which are read in (in bytes)",
           type = int,
    )
    parser.add_argument(
        "--convert-input-media-to-GIF",
        action = "store_true",
          dest = "images2gif",
          help = "convert the input media (\"--input-media\") to an output GIF image (\"--output-media\")",
    )
    parser.add_argument(
        "--convert-input-media-to-MP4",
        action = "store_true",
          dest = "images2mp4",
          help = "convert the input media (\"--input-media\") to an output MP4 video",
    )
    parser.add_argument(
        "--convert-input-media-to-PDF",
        action = "store_true",
          dest = "images2pdf",
          help = "convert the input media (\"--input-media\") to an output PDF document (\"--output-media\")",
    )
    parser.add_argument(
        "--convert-input-media-to-WEBP",
        action = "store_true",
          dest = "images2webp",
          help = "convert the input media (\"--input-media\") to an output WEBP image (\"--output-media\")",
    )
    parser.add_argument(
        "--debug",
        action = "store_true",
          help = "print debug messages",
    )
    parser.add_argument(
        "--dont-strip",
        action = "store_true",
          dest = "dontStrip",
          help = "don't strip metadata from the output media",
    )
    parser.add_argument(
        "--exiftool-path",
        default = shutil.which("exiftool"),
           dest = "exiftoolPath",
           help = "the path to the \"exiftool\" binary",
           type = str,
    )
    parser.add_argument(
        "--ffmpeg-path",
        default = shutil.which("ffmpeg7") if platform.system() == "Darwin" else shutil.which("ffmpeg"),
           dest = "ffmpegPath",
           help = "the path to the \"ffmpeg\" binary",
           type = str,
    )
    parser.add_argument(
        "--ffprobe-path",
        default = shutil.which("ffprobe7") if platform.system() == "Darwin" else shutil.which("ffprobe"),
           dest = "ffprobePath",
           help = "the path to the \"ffprobe\" binary",
           type = str,
    )
    parser.add_argument(
        "--fps",
        default = 25.0,
           help = "the frames per second of the output GIF/MP4/WEBP media",
           type = float,
    )
    parser.add_argument(
        "--gifsicle-path",
        default = shutil.which("gifsicle"),
           dest = "gifsiclePath",
           help = "the path to the \"gifsicle\" binary",
           type = str,
    )
    parser.add_argument(
        "--input-media",
         dest = "inputMedia",
         help = "the input media",
        nargs = "+",
         type = str,
    )
    parser.add_argument(
        "--jpegtran-path",
        default = shutil.which("jpegtran"),
           dest = "jpegtranPath",
           help = "the path to the \"jpegtran\" binary",
           type = str,
    )
    parser.add_argument(
        "--lossless",
        action = "store_true",
          help = "write lossless output WEBP image",
    )
    parser.add_argument(
        "--metadata-author",
        default = "My Author",
           dest = "author",
           help = "the author of the output PDF document",
           type = str,
    )
    parser.add_argument(
        "--metadata-keywords",
        default = "My Keywords",
           dest = "keywords",
           help = "the keywords of the output PDF document",
           type = str,
    )
    parser.add_argument(
        "--metadata-subject",
        default = "My Subject",
           dest = "subject",
           help = "the subject of the output PDF document",
           type = str,
    )
    parser.add_argument(
        "--metadata-title",
        default = "My Title",
           dest = "title",
           help = "the title of the output PDF document",
           type = str,
    )
    parser.add_argument(
        "--metaflac-path",
        default = shutil.which("metaflac"),
           dest = "metaflacPath",
           help = "the path to the \"metaflac\" binary",
           type = str,
    )
    parser.add_argument(
        "--method",
        default = 6,
           help = "the method used to write the output WEBP image",
           type = int,
    )
    parser.add_argument(
        "--mode",
        default = "RGB",
           help = "the mode of the output media",
           type = str,
    )
    parser.add_argument(
        "--mp4file-path",
        default = shutil.which("mp4file"),
           dest = "mp4filePath",
           help = "the path to the \"mp4file\" binary",
           type = str,
    )
    parser.add_argument(
        "--optimise-input-FLAC-media",
        action = "store_true",
          dest = "optimiseFlac",
          help = "optimise the first input FLAC media (\"--input-media\") and replace it if space can be saved",
    )
    parser.add_argument(
        "--optimise-input-MP4-media",
        action = "store_true",
          dest = "optimiseMp4",
          help = "optimise the first input MP4 media (\"--input-media\") and replace it if space can be saved",
    )
    parser.add_argument(
        "--optipng-path",
        default = shutil.which("optipng"),
           dest = "optipngPath",
           help = "the path to the \"optipng\" binary",
           type = str,
    )
    parser.add_argument(
        "--output-media",
        dest = "outputMedia",
        help = "the output media",
        type = str,
    )
    parser.add_argument(
        "--print-FLAC-blocks",
        action = "store_true",
          dest = "printFlacBlocks",
          help = "print the blocks in the first input FLAC media (\"--input-media\")",
    )
    parser.add_argument(
        "--print-MP4-atoms",
        action = "store_true",
          dest = "printMp4Atoms",
          help = "print the atoms in the first input MP4 media (\"--input-media\")",
    )
    parser.add_argument(
        "--progressive",
        action = "store_true",
          help = "write progressive output JPG image",
    )
    parser.add_argument(
        "--quality",
        default = 95,
           help = "the quality of the output JPG/WEBP image",
           type = int,
    )
    parser.add_argument(
        "--resoluton",
        default = 300,
           help = "the resolution of the JPGs in the output PDF (has no effect on the JPGs themselves, but the physical size of the PDF is derived from the pixel size of the JPGs)",
           type = int,
    )
    parser.add_argument(
        "--screen-width",
        default = -1,
           dest = "screenWidth",
           help = "resize the input image to fit inside a screen of this width",
           type = int,
    )
    parser.add_argument(
        "--screen-height",
        default = -1,
           dest = "screenHeight",
           help = "resize the input image to fit inside a screen of this height",
           type = int,
    )
    parser.add_argument(
        "--timeout",
        default = 60.0,
           help = "the timeout for any requests/subprocess calls (in seconds)",
           type = float,
    )
    args = parser.parse_args()

    # **************************************************************************

    # Check what needs to be done ...
    if args.images2gif:
        images2gif(
            args.inputMedia,
            args.outputMedia,
                 chunksize = args.chunksize,
                     debug = args.debug,
              exiftoolPath = args.exiftoolPath,
                       fps = args.fps,
              gifsiclePath = args.gifsiclePath,
              jpegtranPath = args.jpegtranPath,
                      mode = args.mode,
                  optimise = True,
               optipngPath = args.optipngPath,
              screenHeight = args.screenHeight,
               screenWidth = args.screenWidth,
                     strip = not args.dontStrip,
                   timeout = args.timeout,
        )
        sys.exit(0)
    if args.images2mp4:
        images2mp4(
            args.inputMedia,
                 chunksize = args.chunksize,
                     debug = args.debug,
                 ensureNFC = True,
                ffmpegPath = args.ffmpegPath,
               ffprobePath = args.ffprobePath,
                       fps = args.fps,
               mp4filePath = args.mp4filePath,
              screenHeight = args.screenHeight,
               screenWidth = args.screenWidth,
                   timeout = args.timeout,
        )
        sys.exit(0)
    if args.images2pdf:
        images2pdf(
            args.inputMedia,
            args.outputMedia,
                    author = args.author,
                  keywords = args.keywords,
                      mode = args.mode,
                  optimise = True,
               progressive = args.progressive,
                   quality = args.quality,
                resolution = args.resoluton,
              screenHeight = args.screenHeight,
               screenWidth = args.screenWidth,
                   subject = args.subject,
                     title = args.title,
        )
        sys.exit(0)
    if args.images2webp:
        images2webp(
            args.inputMedia,
            args.outputMedia,
                      exif = None,
                       fps = args.fps,
                  lossless = args.lossless,
                    method = args.method,
             minimize_size = True,
                      mode = args.mode,
                   quality = args.quality,
              screenHeight = args.screenHeight,
               screenWidth = args.screenWidth,
        )
        sys.exit(0)
    if args.optimiseFlac:
        optimise_FLAC(
            args.inputMedia[0],
               chunksize = args.chunksize,
                   debug = args.debug,
            metaflacPath = args.metaflacPath,
                 timeout = args.timeout,
        )
        sys.exit(0)
    if args.optimiseMp4:
        optimise_MP4(
            args.inputMedia[0],
                  debug = args.debug,
            mp4filePath = args.mp4filePath,
                timeout = args.timeout,
        )
        sys.exit(0)
    if args.printFlacBlocks:
        print_FLAC_blocks(
            args.inputMedia[0],
        )
        sys.exit(0)
    if args.printMp4Atoms:
        print_MP4_atoms(
            args.inputMedia[0],
        )
        sys.exit(0)

    # Print catch ...
    print("The see the options for this wrapper, run it again with \"--help\".")
