module Server.Tests

open System
open System.IO
open Xunit
open Shared
open BitMiracle.LibTiff.Classic
open FilmImage

/// Unwraps a successful workflow result for test assertions.
let unwrap outcome =
    match outcome with
    | Ok value -> value
    | Error error -> failwith error

/// Represents a synthetic calibrated acquisition with fixed reference.
let acquisition = {
    MachineId = "m"
    BeamId = "b"
    MeasurementDate = "2020-01-01"
    Operator = "test"
    DepthMm = 0.0
    AtNominalFsd = true
    ProtocolId = "p"
    UnexposedRed = 60000.0
    ReferenceRegion = None
    ReferenceSd = None
    ReferenceSource = "Test"
    DpiOverride = None
    CalibrationId = "cal"
    Calibration = [| { NetOd = 0.0; DoseGy = 0.0 }; { NetOd = 0.5; DoseGy = 5.0 } |]
    DetectionNetOd = 0.05
    AnodeCathodeAxis = "LR"
    Notes = "Synthetic, not clinical"
}

/// Creates a noiseless synthetic circular field with a 2 mm 20–80% edge.
let fieldSignal x y cx cy diameter =
    let radius = sqrt ((x - cx) * (x - cx) + (y - cy) * (y - cy)) * 0.1
    max 0.0 (min 1.0 ((diameter / 2.0 + 1.6666667 - radius) / 3.3333334))

/// Generates multiple circular exposures on a synthetic 16-bit RGB image.
let synthetic () =
    let width, height = 950, 560

    let red =
        Array.init (width * height) (fun i ->
            let x, y = float (i % width), float (i / width)

            let signal =
                max (fieldSignal x y 240.0 280.0 20.0) (fieldSignal x y 680.0 280.0 30.0)

            uint16 (Math.Round(60000.0 / Math.Pow(10.0, 0.2 * signal))))

    {
        Width = width
        Height = height
        MmPerPixelX = 0.1
        MmPerPixelY = 0.1
        Red = red
        Preview = ""
        Format = {
            BitsPerChannel = 16
            ChannelCount = 3
            ReportedDpiX = Some 254.0
            ReportedDpiY = Some 254.0
            EffectiveDpiX = 254.0
            EffectiveDpiY = 254.0
            ScaleSource = "TIFF metadata"
            LegacyReasons = [| "Nonstandard DPI" |]
        }
    }

/// Writes the original 48-bit TIFF fixture without losing channel precision.
let writeTiff path (image: Image) =
    use tif = Tiff.Open(path, "w")
    tif.SetField(TiffTag.IMAGEWIDTH, image.Width) |> ignore
    tif.SetField(TiffTag.IMAGELENGTH, image.Height) |> ignore
    tif.SetField(TiffTag.BITSPERSAMPLE, 16) |> ignore
    tif.SetField(TiffTag.SAMPLESPERPIXEL, 3) |> ignore
    tif.SetField(TiffTag.PHOTOMETRIC, Photometric.RGB) |> ignore
    tif.SetField(TiffTag.PLANARCONFIG, PlanarConfig.CONTIG) |> ignore
    tif.SetField(TiffTag.ORIENTATION, Orientation.TOPLEFT) |> ignore
    tif.SetField(TiffTag.RESOLUTIONUNIT, ResUnit.INCH) |> ignore
    tif.SetField(TiffTag.XRESOLUTION, 254.0) |> ignore
    tif.SetField(TiffTag.YRESOLUTION, 254.0) |> ignore
    tif.SetField(TiffTag.ROWSPERSTRIP, 32) |> ignore
    tif.SetField(TiffTag.COMPRESSION, Compression.LZW) |> ignore

    for y in 0 .. image.Height - 1 do
        let row = Array.zeroCreate<byte> (image.Width * 6)

        for x in 0 .. image.Width - 1 do
            let i = x * 6
            Array.Copy(BitConverter.GetBytes(image.Red[y * image.Width + x]), 0, row, i, 2)
            Array.Copy(BitConverter.GetBytes(40000us), 0, row, i + 2, 2)
            Array.Copy(BitConverter.GetBytes(50000us), 0, row, i + 4, 2)

        Assert.True(tif.WriteScanline(row, y))

/// Runs a test in a disposable isolated directory.
let withDirectory work =
    let dir = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(dir) |> ignore

    try
        work dir
    finally
        Directory.Delete(dir, true)

/// Tests lossless optical-density conversion and non-extrapolating calibration.
[<Fact>]
let ``Optical density and dose calibration`` () =
    Assert.Equal(1.0, FilmImage.netOd 60000.0 6000.0, 8)
    Assert.Equal(2.0, Analysis.response acquisition.Calibration 0.2, 8)
    Assert.True(Double.IsNaN(Analysis.response acquisition.Calibration 0.51))
    Assert.Equal(0.0, Analysis.response acquisition.Calibration -0.02)

/// Rejects decreasing calibration data.
[<Fact>]
let ``Invalid calibration is rejected`` () =
    match
        Analysis.validateCalibration [|
            { NetOd = 0.0; DoseGy = 0.0 }
            { NetOd = 0.1; DoseGy = 2.0 }
            { NetOd = 0.2; DoseGy = 1.0 }
        |]
    with
    | Error _ -> ()
    | Ok() -> failwith "Nonmonotonic calibration accepted."

/// Checks multi-field detection and analytical profile metrics.
[<Fact>]
let ``Two circles match unique applicators and known penumbra`` () =
    let image = synthetic ()
    let candidates = Detection.candidates image acquisition
    Assert.Equal(2, candidates.Length)

    let apps = [|
        {
            Id = "20"
            Name = "20"
            DiameterMm = 20.0
        }
        {
            Id = "30"
            Name = "30"
            DiameterMm = 30.0
        }
    |]

    let selections = Detection.propose apps candidates
    Assert.Equal(2, selections.Length)

    for selection in selections do
        let app = apps |> Array.find (fun a -> a.Id = selection.ApplicatorId)
        let _, lr, tg = Analysis.analyze image acquisition selection app |> unwrap
        Assert.InRange(lr.DiameterMm, app.DiameterMm - 0.15, app.DiameterMm + 0.15)
        Assert.InRange(tg.DiameterMm, app.DiameterMm - 0.15, app.DiameterMm + 0.15)
        Assert.InRange(lr.LeftPenumbraMm, 1.9, 2.1)
        Assert.InRange(tg.RightPenumbraMm, 1.9, 2.1)
        Assert.InRange(lr.HomogeneityPercent, 0.0, 0.1)

/// Tests 16-bit compressed TIFF decoding and physical resolution.
[<Fact>]
let ``TIFF preserves red precision and physical spacing`` () =
    withDirectory (fun dir ->
        let original = synthetic ()
        let path = Path.Combine(dir, "film.tiff")
        writeTiff path original
        let decoded = FilmImage.read path |> unwrap
        Assert.Equal(0.1, decoded.MmPerPixelX, 8)
        Assert.Equal(0.1, decoded.MmPerPixelY, 8)
        Assert.True(decoded.Red = original.Red)
        Assert.StartsWith("data:image/bmp;base64,", decoded.Preview))

/// Ensures failed or cropped profiles do not return artificial metrics.
[<Fact>]
let ``Cropped or saturated profile fails`` () =
    let image = synthetic ()

    let app = {
        Id = "20"
        Name = "20"
        DiameterMm = 20.0
    }

    let selection = {
        ApplicatorId = "20"
        X = 5.0
        Y = 5.0
    }

    match Analysis.analyze image acquisition selection app with
    | Error _ -> ()
    | Ok _ -> failwith "Cropped film was accepted."

/// Verifies original scan retention, review isolation, historical baselines and restart persistence.
[<Fact>]
let ``Historical workflow is atomic and baseline is date effective`` () =
    withDirectory (fun dir ->
        let path = Path.Combine(dir, "original.tif")
        writeTiff path (synthetic ())
        let raw = File.ReadAllBytes path
        let db = Path.Combine(dir, "qa.sqlite")
        let store = Repository.Store db

        let machine =
            Workflow.register store {
                Name = "Synthetic kV"
                Kvp = 50
                Filter = "F1"
                DiametersMm = [| 20.0; 30.0 |]
            }
            |> unwrap

        let acquisition = {
            acquisition with
                MachineId = machine.Id
                BeamId = machine.Beams[0].Id
        }

        let import date =
            let draft =
                Workflow.importFilm store {
                    FileName = "original.tif"
                    Base64 = Convert.ToBase64String raw
                    Acquisition = {
                        acquisition with
                            MeasurementDate = date
                    }
                }
                |> unwrap

            let draft =
                if date = "2019-01-01" then
                    // Reset the existing draft to simulate an ROI reference chosen after upload.
                    Workflow.setReference store {
                        DraftId = draft.Id
                        X = 50.0
                        Y = 50.0
                        Dedicated = false
                    }
                    |> unwrap
                else
                    draft

            let request = {
                DraftId = draft.Id
                Selections = draft.Selections
            }

            let prior = store.Fields().Length
            Workflow.review store request |> unwrap |> ignore
            Assert.Equal(prior, store.Fields().Length)
            let saved = Workflow.save store request |> unwrap

            match Workflow.save store request with
            | Error _ -> ()
            | Ok _ -> failwith "Duplicate save accepted"

            saved

        let earlier = import "2019-01-01"
        let reference = import "2020-01-01"
        let later = import "2021-01-01"

        let refField =
            reference.Fields |> Array.find (fun e -> e.Field.Applicator.DiameterMm = 20.0)

        Workflow.approve store {
            FieldId = refField.Field.Id
            ApprovedBy = "reviewer"
        }
        |> unwrap
        |> ignore

        let reopened = Repository.Store db
        let history = (Workflow.workspace reopened).History
        Assert.Equal(6, history.Length)

        let before =
            history
            |> Array.find (fun e -> e.Field.ScanId = earlier.Draft.Id && e.Field.Applicator.DiameterMm = 20.0)

        let after =
            history
            |> Array.find (fun e -> e.Field.ScanId = later.Draft.Id && e.Field.Applicator.DiameterMm = 20.0)

        Assert.True(before.Comparison.IsNone)
        Assert.True(after.Comparison.IsSome)
        Assert.Equal("2020-01-01", after.Comparison.Value.ReferenceDate)
        Assert.Equal(0.0, after.Comparison.Value.TGMaxDifference, 8)
        let _, retained, approved = reopened.GetDraft(later.Draft.Id).Value
        Assert.True(approved)
        Assert.True((raw = retained)))

/// Tests 8-bit legacy import and explicit missing-DPI recovery.
[<Fact>]
let ``Legacy grayscale receives a label and requires known scale`` () =
    withDirectory (fun dir ->
        let path = Path.Combine(dir, "legacy.tif")

        do
            use tif = Tiff.Open(path, "w")
            tif.SetField(TiffTag.IMAGEWIDTH, 100) |> ignore
            tif.SetField(TiffTag.IMAGELENGTH, 100) |> ignore
            tif.SetField(TiffTag.BITSPERSAMPLE, 8) |> ignore
            tif.SetField(TiffTag.SAMPLESPERPIXEL, 1) |> ignore
            tif.SetField(TiffTag.PHOTOMETRIC, Photometric.MINISBLACK) |> ignore
            tif.SetField(TiffTag.PLANARCONFIG, PlanarConfig.CONTIG) |> ignore
            tif.SetField(TiffTag.ORIENTATION, Orientation.TOPLEFT) |> ignore
            tif.SetField(TiffTag.ROWSPERSTRIP, 10) |> ignore

            for y in 0..99 do
                Assert.True(tif.WriteScanline(Array.create 100 200uy, y))

        match FilmImage.read path with
        | Error _ -> ()
        | Ok _ -> failwith "Missing physical scale was not rejected."

        let decoded = FilmImage.readWithDpi (Some 150.0) path |> unwrap
        Assert.Equal(51400us, decoded.Red[0])
        Assert.Equal(8, decoded.Format.BitsPerChannel)
        Assert.Equal(1, decoded.Format.ChannelCount)
        Assert.Equal("Manual override", decoded.Format.ScaleSource)
        Assert.NotEmpty(decoded.Format.LegacyReasons)
        Assert.Equal(25.4 / 150.0, decoded.MmPerPixelX, 8))

/// Verifies a separate unirradiated TIFF is retained and shared by every irradiation.
[<Fact>]
let ``Dedicated reference TIFF applies to every field`` () =
    withDirectory (fun dir ->
        let image = synthetic ()

        let blank = {
            image with
                Red = Array.create image.Red.Length 60000us
        }

        let filmPath = Path.Combine(dir, "fields.tif")
        let referencePath = Path.Combine(dir, "blank.tif")
        writeTiff filmPath image
        writeTiff referencePath blank
        let store = Repository.Store(Path.Combine(dir, "qa.sqlite"))

        let machine =
            Workflow.register store {
                Name = "Test"
                Kvp = 50
                Filter = "F"
                DiametersMm = [| 20.0; 30.0 |]
            }
            |> unwrap

        let acq = {
            acquisition with
                MachineId = machine.Id
                BeamId = machine.Beams[0].Id
                UnexposedRed = 0.0
        }

        let draft =
            Workflow.importFilm store {
                FileName = "fields.tif"
                Base64 = Convert.ToBase64String(File.ReadAllBytes filmPath)
                Acquisition = acq
            }
            |> unwrap

        Assert.Empty draft.Selections
        let blankBytes = File.ReadAllBytes referencePath

        let imported =
            Workflow.uploadReference store {
                DraftId = draft.Id
                FileName = "blank.tif"
                Base64 = Convert.ToBase64String blankBytes
            }
            |> unwrap

        Assert.True(imported.ReferenceFilm.IsSome)

        let revised =
            Workflow.setReference store {
                DraftId = draft.Id
                X = 200.0
                Y = 200.0
                Dedicated = true
            }
            |> unwrap

        Assert.Equal(60000.0, revised.Acquisition.UnexposedRed, 8)
        Assert.Equal(2, revised.Selections.Length)

        let saved =
            Workflow.save store {
                DraftId = draft.Id
                Selections = revised.Selections
            }
            |> unwrap

        for field in saved.Fields do
            Assert.Equal(60000.0, field.Field.Acquisition.UnexposedRed, 8)
            Assert.StartsWith("Dedicated unirradiated TIFF", field.Field.Acquisition.ReferenceSource)

        Assert.True((store.ReferenceBytes(draft.Id).Value = blankBytes)))