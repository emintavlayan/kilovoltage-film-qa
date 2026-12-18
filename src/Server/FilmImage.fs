module FilmImage

open System
open System.IO
open BitMiracle.LibTiff.Classic
open FsToolkit.ErrorHandling
open Shared

type Image = {
    Width: int
    Height: int
    MmPerPixelX: float
    MmPerPixelY: float
    Red: uint16 array
    Preview: string
    Format: FilmFormat
}

let maxBytes = 100 * 1024 * 1024
let maxPixels = 24_000_000

/// Builds a browser-compatible downsampled RGB BMP without affecting analysis pixels.
let private bitmap width height (pixels: byte array) =
    let stride = ((width * 3 + 3) / 4) * 4
    use stream = new MemoryStream()
    use writer = new BinaryWriter(stream)
    writer.Write(0x4D42us)
    writer.Write(54 + stride * height)
    writer.Write(0)
    writer.Write(54)
    writer.Write(40)
    writer.Write(width)
    writer.Write(-height)
    writer.Write(1us)
    writer.Write(24us)
    writer.Write(0)
    writer.Write(stride * height)

    for _ in 1..4 do
        writer.Write(0)

    for y in 0 .. height - 1 do
        writer.Write(pixels, y * width * 3, width * 3)
        writer.Write(Array.zeroCreate<byte> (stride - width * 3))

    writer.Flush()
    "data:image/bmp;base64," + Convert.ToBase64String(stream.ToArray())

/// Reads single-page contiguous unsigned RGB or grayscale TIFFs with explicit physical scale.
let readWithDpi (overrideDpi: float option) (path: string) : Result<Image, string> =
    try
        use tif = Tiff.Open(path, "r")

        if isNull tif then
            Error "Cannot open the TIFF."
        else
            let intTag tag =
                let field = tif.GetFieldDefaulted(tag)
                if isNull field then 0 else field[0].ToInt()

            let resolution tag =
                let field = tif.GetField(tag)
                if isNull field then 0.0 else float (field[0].ToFloat())

            let width, height = intTag TiffTag.IMAGEWIDTH, intTag TiffTag.IMAGELENGTH
            let bits, channels = intTag TiffTag.BITSPERSAMPLE, intTag TiffTag.SAMPLESPERPIXEL
            let unit = intTag TiffTag.RESOLUTIONUNIT
            let rx, ry = resolution TiffTag.XRESOLUTION, resolution TiffTag.YRESOLUTION

            result {
                do!
                    Result.requireTrue
                        "Unsupported TIFF dimensions."
                        (width > 0 && height > 0 && int64 width * int64 height <= int64 maxPixels)

                do! Result.requireTrue "Expected one TIFF page." (tif.NumberOfDirectories() = 1s)
                let photometric = intTag TiffTag.PHOTOMETRIC
                let rgb = photometric = int Photometric.RGB && (channels = 3 || channels = 4)

                let gray =
                    (photometric = int Photometric.MINISBLACK
                     || photometric = int Photometric.MINISWHITE)
                    && channels = 1

                do!
                    Result.requireTrue
                        "Supported formats: contiguous unsigned 8/16-bit RGB(A) or grayscale TIFF."
                        ((bits = 8 || bits = 16)
                         && (rgb || gray)
                         && intTag TiffTag.PLANARCONFIG = int PlanarConfig.CONTIG
                         && intTag TiffTag.SAMPLEFORMAT = int SampleFormat.UINT)

                do!
                    Result.requireTrue
                        "Export with top-left orientation and non-tiled strips."
                        (intTag TiffTag.ORIENTATION = int Orientation.TOPLEFT && not (tif.IsTiled()))

                let validMetadata =
                    (unit = int ResUnit.INCH || unit = int ResUnit.CENTIMETER)
                    && Double.IsFinite rx
                    && Double.IsFinite ry
                    && rx > 0.0
                    && ry > 0.0

                let reportedX, reportedY =
                    if validMetadata then
                        let factor = if unit = int ResUnit.INCH then 1.0 else 2.54
                        Some(rx * factor), Some(ry * factor)
                    else
                        None, None

                let! dpiX, dpiY, source =
                    match overrideDpi, reportedX, reportedY with
                    | Some dpi, _, _ -> Ok(dpi, dpi, "Manual override")
                    | None, Some x, Some y -> Ok(x, y, "TIFF metadata")
                    | _ ->
                        Error
                            "No valid physical DPI metadata. Enter the known scan DPI as a manual override; do not guess."

                do!
                    Result.requireTrue
                        "Effective DPI must be finite and between 10 and 2400."
                        (Double.IsFinite dpiX
                         && Double.IsFinite dpiY
                         && dpiX >= 10.0
                         && dpiY >= 10.0
                         && dpiX <= 2400.0
                         && dpiY <= 2400.0)

                let sx, sy = 25.4 / dpiX, 25.4 / dpiY

                let reasons = [|
                    if bits <> 16 then
                        yield sprintf "%d-bit channels (current protocol: 16-bit)" bits
                    if not rgb || channels <> 3 then
                        yield sprintf "%d-channel TIFF (current protocol: 3-channel RGB)" channels
                    if abs (dpiX - 300.0) > 1.0 || abs (dpiY - 300.0) > 1.0 then
                        yield "Effective resolution differs from 300 DPI"
                    if overrideDpi.IsSome then
                        yield "Physical scale manually overridden"
                |]

                let format = {
                    BitsPerChannel = bits
                    ChannelCount = channels
                    ReportedDpiX = reportedX
                    ReportedDpiY = reportedY
                    EffectiveDpiX = dpiX
                    EffectiveDpiY = dpiY
                    ScaleSource = source
                    LegacyReasons = reasons
                }

                let red = Array.zeroCreate<uint16> (width * height)
                let factor = max 1 (int (ceil (float (max width height) / 1100.0)))
                let pw, ph = (width + factor - 1) / factor, (height + factor - 1) / factor
                let preview = Array.zeroCreate<byte> (pw * ph * 3)
                let row = Array.zeroCreate<byte> (tif.ScanlineSize())
                let bytesPerChannel = bits / 8
                let bytesPerPixel = channels * bytesPerChannel

                if row.Length < width * bytesPerPixel then
                    failwith "Invalid TIFF scanline."

                /// Converts an unsigned source sample to the common 16-bit intensity range.
                let channel offset =
                    let value =
                        if bits = 16 then
                            BitConverter.ToUInt16(row, offset)
                        else
                            uint16 row[offset] * 257us

                    if photometric = int Photometric.MINISWHITE then
                        65535us - value
                    else
                        value

                for y in 0 .. height - 1 do
                    if not (tif.ReadScanline(row, y)) then
                        failwith "Failed to decode TIFF scanline."

                    for x in 0 .. width - 1 do
                        let p = x * bytesPerPixel
                        let r = channel p
                        red[y * width + x] <- r

                        if y % factor = 0 && x % factor = 0 then
                            let i = ((y / factor) * pw + x / factor) * 3

                            let g, b =
                                if rgb then
                                    channel (p + bytesPerChannel), channel (p + 2 * bytesPerChannel)
                                else
                                    r, r

                            preview[i] <- byte (b >>> 8)
                            preview[i + 1] <- byte (g >>> 8)
                            preview[i + 2] <- byte (r >>> 8)

                return {
                    Width = width
                    Height = height
                    MmPerPixelX = sx
                    MmPerPixelY = sy
                    Red = red
                    Preview = bitmap pw ph preview
                    Format = format
                }
            }
    with e ->
        Error("Invalid TIFF: " + e.Message)

/// Reads with the original TIFF resolution metadata.
let read path = readWithDpi None path

/// Calculates net optical density from the measured unexposed film reference.
let netOd unexposed (pixel: float) =
    if pixel <= 0.0 || pixel >= 65535.0 then
        nan
    else
        log10 (unexposed / pixel)

/// Interpolates the original red-channel signal at a subpixel location.
let sample image x y =
    if
        x < 0.0
        || y < 0.0
        || x >= float (image.Width - 1)
        || y >= float (image.Height - 1)
    then
        nan
    else
        let ix, iy = int x, int y
        let dx, dy = x - float ix, y - float iy
        let pixel px py = float image.Red[py * image.Width + px]

        let a, b, c, d =
            pixel ix iy, pixel (ix + 1) iy, pixel ix (iy + 1), pixel (ix + 1) (iy + 1)

        if [ a; b; c; d ] |> List.exists (fun p -> p <= 0.0 || p >= 65535.0) then
            nan
        else
            (1.0 - dy) * ((1.0 - dx) * a + dx * b) + dy * ((1.0 - dx) * c + dx * d)