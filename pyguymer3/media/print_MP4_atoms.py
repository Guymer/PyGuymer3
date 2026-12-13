#!/usr/bin/env python3

# Define function ...
def print_MP4_atoms(
    fname,
    /,
):
    # NOTE: The following websites have some very useful information on how to
    #       parse MP4 files - the first just forgot to say that integers are
    #       big-endian.
    #         * http://atomicparsley.sourceforge.net/mpeg-4files.html
    #         * https://developer.apple.com/library/archive/documentation/QuickTime/QTFF/QTFFChap2/qtff2.html
    #         * https://wiki.multimedia.cx/index.php/QuickTime_container

    # Import standard modules ...
    import os
    import re
    import struct

    # Import sub-functions ...
    from ..convert_bytes_to_pretty_bytes import convert_bytes_to_pretty_bytes

    # Open MP4 read-only ...
    with open(
        fname,
        mode = "rb",
    ) as fObj:
        # Create short-hand ...
        fsize = os.path.getsize(fname)                                          # [B]

        # Set trigger ...
        foundFTYP = False

        # Loop over entire contents of MP4 ...
        while fObj.tell() < fsize:
            # Attempt to read 4 bytes as a big-endian un-signed 32-bit integer ...
            val, = struct.unpack(">I", fObj.read(4))                            # [B]
            off = 4                                                             # [B]

            # Extract atom name ...
            name = fObj.read(4).decode("utf-8")
            off += 4                                                            # [B]

            # Check that it matches the pattern ...
            if re.match(r"[a-z][a-z][a-z][a-z]", name) is None:
                raise Exception(f"\"{name}\" is not an atom name in \"{fname}\"") from None

            # Check that it is a MP4 file ...
            if not foundFTYP and name != "ftyp":
                raise Exception(f"\"{fname}\" is not a MP4") from None

            # Set trigger ...
            foundFTYP = True

            # Check the length ...
            if val == 0:
                # NOTE: This atom runs until EOF.

                # Print summary ...
                print(f"{name} is the remainder of the file")

                # Stop looping ...
                break

            # Check the length ...
            if val == 1:
                # NOTE: This atom has 64-bit sizes.

                # Attempt to read 8 bytes as a big-endian un-signed 64-bit
                # integer ...
                val, = struct.unpack(">Q", fObj.read(8))                        # [B]
                off += 8                                                        # [B]

                # Print summary ...
                size, units = convert_bytes_to_pretty_bytes(val)
                print(f"{name} is {size:6.1f} {units:3s} long (as a 64-bit atom)")
            else:
                # Print summary ...
                size, units = convert_bytes_to_pretty_bytes(val)
                print(f"{name} is {size:6.1f} {units:3s} long (as a 32-bit atom)")

            # Skip to the end of the atom ...
            fObj.seek(val - off, os.SEEK_CUR)
