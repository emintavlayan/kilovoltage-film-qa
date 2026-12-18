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
    tif.SetField(TiffTag.XRESOLUTION, image.Format.EffectiveDpiX) |> ignore
    tif.SetField(TiffTag.YRESOLUTION, image.Format.EffectiveDpiY) |> ignore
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
        Assert.True((raw = retained))

        // Revoking the only baseline leaves both the measurement and its TIFF untouched.
        let cleared = Workflow.clearBaseline reopened refField.Field.Id |> unwrap
        Assert.Equal(6, cleared.History.Length)
        Assert.Empty(reopened.Baselines())
        Assert.True(cleared.History |> Array.forall (fun e -> e.Comparison.IsNone))
        Assert.True(reopened.GetDraft(reference.Draft.Id).IsSome)
        Assert.True(Workflow.clearBaseline reopened refField.Field.Id |> Result.isError)

        // Recreate two chronological references, then undo the newer one.
        let priorField =
            earlier.Fields |> Array.find (fun e -> e.Field.Applicator.DiameterMm = 20.0)

        for field in [ priorField; refField ] do
            Workflow.approve reopened {
                FieldId = field.Field.Id
                ApprovedBy = "reviewer"
            }
            |> unwrap
            |> ignore

        let reverted = Workflow.clearBaseline reopened refField.Field.Id |> unwrap

        let laterResult =
            reverted.History |> Array.find (fun e -> e.Field.Id = after.Field.Id)

        Assert.Equal(priorField.Field.Id, laterResult.Comparison.Value.ReferenceId)

        Assert.True(
            (reverted.History |> Array.find (fun e -> e.Field.Id = refField.Field.Id))
                .Baseline.IsNone
        )

        // Deleting an active baseline also removes its designation, while preserving sibling fields.
        let deleted = Workflow.deleteField reopened priorField.Field.Id |> unwrap
        Assert.Equal(5, deleted.History.Length)
        Assert.Empty(reopened.Baselines())
        Assert.True(deleted.History |> Array.forall (fun e -> e.Comparison.IsNone))
        Assert.True(Workflow.deleteField reopened priorField.Field.Id |> Result.isError)

        let reopenedAgain = Repository.Store db
        let remaining = Workflow.getScan reopenedAgain earlier.Draft.Id |> unwrap
        Assert.Single(remaining.Fields) |> ignore
        Assert.Single(remaining.Draft.Selections) |> ignore
        Assert.Equal(30.0, remaining.Fields[0].Field.Applicator.DiameterMm)
        Assert.Equal(5, (Workflow.workspace reopenedAgain).History.Length)
        Assert.Empty(reopenedAgain.Baselines()))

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

        Assert.Equal(2, draft.Selections.Length)
        Assert.Equal(0.0, draft.Acquisition.UnexposedRed)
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

        Assert.True((store.ReferenceBytes(draft.Id).Value = blankBytes))

        // A field deletion retains both original TIFFs while any sibling still exists.
        Workflow.deleteField store saved.Fields[0].Field.Id |> unwrap |> ignore
        let remaining = Workflow.getScan store draft.Id |> unwrap
        Assert.Single(remaining.Fields) |> ignore
        Assert.Single(remaining.Draft.Selections) |> ignore
        let _, retained, approved = store.GetDraft(draft.Id).Value
        Assert.True(approved)
        Assert.True((retained = File.ReadAllBytes filmPath))
        Assert.True((store.ReferenceBytes(draft.Id).Value = blankBytes))

        // The last field deletion removes the parent scan and dedicated reference.
        let cleared = Workflow.deleteField store remaining.Fields[0].Field.Id |> unwrap
        Assert.Empty(cleared.History)
        Assert.True(store.GetDraft(draft.Id).IsNone)
        Assert.True(store.ReferenceBytes(draft.Id).IsNone)
        Assert.True(Workflow.getScan store draft.Id |> Result.isError)
        Assert.Single(store.Machines()) |> ignore)

/// Reproduces the 20 mm candidate previously claimed by the 30 mm applicator.
[<Fact>]
let ``Closest nominal size wins for one detected circle`` () =
    let apps = [|
        for d in [ 20; 30; 40; 60 ] ->
            {
                Id = string d
                Name = string d
                DiameterMm = float d
            }
    |]

    let candidate = {
        X = 100.0
        Y = 90.0
        DiameterMm = 21.0
        Circularity = 0.99
        FitResidualMm = 0.1
    }

    let selections = Detection.propose apps [| candidate |]
    Assert.Single selections |> ignore
    Assert.Equal("20", selections[0].ApplicatorId)

/// Verifies configuration seeding is idempotent and preserves previously registered identities.
[<Fact>]
let ``Machine file seeds all sixteen commissioned combinations without replacing identifiers`` () =
    withDirectory (fun dir ->
        let store = Repository.Store(Path.Combine(dir, "qa.sqlite"))

        let old =
            Workflow.register store {
                Name = "XSrathl100"
                Kvp = 50
                Filter = "F2"
                DiametersMm = [| 20.0 |]
            }
            |> unwrap

        let config = Path.Combine(AppContext.BaseDirectory, "machines.json")
        MachineConfiguration.seed store config
        MachineConfiguration.seed store config
        let machine = Assert.Single(store.Machines())
        Assert.Equal(old.Id, machine.Id)
        Assert.Equal(old.Beams[0].Id, machine.Beams[0].Id)
        Assert.Equal(old.Beams[0].Applicators[0].Id, machine.Beams[0].Applicators[0].Id)
        Assert.Equal<int array>([| 50; 80; 95; 100 |], machine.Beams |> Array.map (fun b -> b.Kvp))
        Assert.Equal(16, machine.Beams |> Array.sumBy (fun b -> b.Applicators.Length)))

/// Checks all filenames in the historical folder resolve to the corresponding configured beam.
[<Fact>]
let ``Historical names map to energy in kVp and diameter in mm`` () =
    for energy in [ 50; 80; 95; 100 ] do
        for diameter in [ 2; 3; 4; 6 ] do
            let name = sprintf "%dkV_%dcm016.tif" energy diameter
            Assert.Equal(Some(energy, float diameter * 10.0), HistoricalNaming.tryMeasurement name)

    Assert.True(HistoricalNaming.isBlank "empty017.tif")
    Assert.False(HistoricalNaming.isTiff "README.txt")
    Assert.Equal(None, HistoricalNaming.tryMeasurement "energy.tif")

/// Allows a cropped outer margin only when every required field crossing remains measurable.
[<Fact>]
let ``Short outer profile margin retains valid field measurements`` () =
    let image = synthetic ()

    let cropped = {
        image with
            Red =
                image.Red
                |> Array.mapi (fun i v -> if i % image.Width < 115 then 65535us else v)
    }

    let app = {
        Id = "20"
        Name = "20 mm"
        DiameterMm = 20.0
    }

    let center = {
        ApplicatorId = "20"
        X = 240.0
        Y = 280.0
    }

    let _, lr, _ = Analysis.analyze cropped acquisition center app |> unwrap
    Assert.InRange(lr.DiameterMm, 19.8, 20.2)
    let _, original, _ = Analysis.analyze image acquisition center app |> unwrap
    Assert.True(lr.Profile.Length < original.Profile.Length)
    Assert.Equal(Some 0.0, Analysis.difference 20.0 lr.Profile original.Profile)

/// Checks a common blank ROI on separate named films of different energy and nominal diameter.
[<Fact>]
let ``Separate historical films use one shared unirradiated region`` () =
    withDirectory (fun dir ->
        let store = Repository.Store(Path.Combine(dir, "qa.sqlite"))
        MachineConfiguration.seed store (Path.Combine(AppContext.BaseDirectory, "machines.json"))
        let machine = Assert.Single(store.Machines())
        let source = synthetic ()

        let blank = {
            source with
                Red = Array.create source.Red.Length 60000us
                Format = {
                    source.Format with
                        EffectiveDpiX = 150.0
                        EffectiveDpiY = 150.0
                }
        }

        let blankPath = Path.Combine(dir, "empty017.tif")
        writeTiff blankPath blank
        let referenceBytes = File.ReadAllBytes blankPath

        for energy, diameter in [ (50, 20.0); (100, 30.0) ] do
            let name = sprintf "%dkV_%dcm016.tif" energy (int diameter / 10)
            let beam, app = HistoricalNaming.resolve machine name |> unwrap

            let image = {
                source with
                    Red =
                        Array.init source.Red.Length (fun i ->
                            let x, y = float (i % source.Width), float (i / source.Width)
                            let dose = fieldSignal x y 450.0 280.0 diameter
                            uint16 (Math.Round(60000.0 / Math.Pow(10.0, 0.2 * dose))))
            }

            let path = Path.Combine(dir, name)
            writeTiff path image

            let draft =
                Workflow.importFilm store {
                    FileName = name
                    Base64 = Convert.ToBase64String(File.ReadAllBytes path)
                    Acquisition = {
                        acquisition with
                            MachineId = machine.Id
                            BeamId = beam.Id
                            UnexposedRed = 0.0
                    }
                }
                |> unwrap

            let detected = Assert.Single(draft.Selections)
            Assert.Equal(app.Id, detected.ApplicatorId)
            Assert.InRange(detected.X, 449.0, 451.0)

            Workflow.uploadReference store {
                DraftId = draft.Id
                FileName = "empty017.tif"
                Base64 = Convert.ToBase64String referenceBytes
            }
            |> unwrap
            |> ignore

            let prepared =
                Workflow.setReference store {
                    DraftId = draft.Id
                    Dedicated = true
                    X = 100.0
                    Y = 100.0
                }
                |> unwrap

            Assert.Equal(60000.0, prepared.Acquisition.UnexposedRed, 8)

            let saved =
                Workflow.save store {
                    DraftId = draft.Id
                    Selections = prepared.Selections
                }
                |> unwrap

            let field = Assert.Single(saved.Fields).Field
            Assert.Equal(app.Id, field.Applicator.Id)
            Assert.Equal(energy, field.BeamKvp)
            Assert.Equal(Some(100.0, 100.0), field.Acquisition.ReferenceRegion)
            Assert.Contains("Reference DPI differs from measurement DPI", field.Format.LegacyReasons)
            Assert.True(store.ReferenceBytes(draft.Id).Value = referenceBytes)

        Assert.Equal(2, store.Fields().Length))

/// Builds a legacy scan with a darker irradiation, broad halo, tilted film border, and marker ink.
let private legacyField () =
    let w, h = 264, 246
    let sx, sy = 25.4 / 96.0, 25.4 / 104.0
    let cx, cy = 144.0, 116.0

    let data =
        Array.init (w * h) (fun i ->
            let x, y = float (i % w), float (i / w)
            let r = sqrt (((x - cx) * sx) ** 2.0 + ((y - cy) * sy) ** 2.0)

            let insideFilm =
                x > 14.0 + 0.04 * y && x < 251.0 + 0.04 * y && y > 15.0 && y < 224.0

            let marker = x > 25.0 && x < 34.0 && y > 26.0 && y < 38.0
            let steep = 0.20 / (1.0 + exp ((r - 20.0) / 0.42))
            let halo = 0.055 / (1.0 + exp ((r - 25.0) / 0.9))

            let red =
                if not insideFilm then 250.0
                elif marker then 15.0
                else 110.0 / (10.0 ** (steep + halo))

            uint16 (round red) * 257us)

    {
        synthetic () with
            Width = w
            Height = h
            MmPerPixelX = sx
            MmPerPixelY = sy
            Red = data
            Format = {
                (synthetic ()).Format with
                    BitsPerChannel = 8
                    EffectiveDpiX = 96.0
                    EffectiveDpiY = 104.0
            }
    }

/// Verifies an off-centre click fits the physical edge rather than a larger low-threshold halo.
[<Fact>]
let ``Seeded circle fit recovers legacy field from an approximate click`` () =
    let image = legacyField ()

    for x, y in [ 144.0, 116.0; 158.0, 105.0; 127.0, 131.0 ] do
        let circle = CircleRefinement.refine image 40.0 x y |> unwrap
        Assert.InRange(abs (circle.X - 144.0) * image.MmPerPixelX, 0.0, 0.7)
        Assert.InRange(abs (circle.Y - 116.0) * image.MmPerPixelY, 0.0, 0.7)
        Assert.InRange(circle.DiameterMm, 38.5, 41.5)
        Assert.InRange(circle.Circularity, 0.7, 1.0)

/// Rejects a flat unirradiated image and an approximate click away from a real field.
[<Fact>]
let ``Refinement does not invent a nominal circle on featureless film`` () =
    let image = legacyField ()

    let blank = {
        image with
            Red = Array.create image.Red.Length 25000us
    }

    match CircleRefinement.refine blank 40.0 144.0 116.0 with
    | Error _ -> ()
    | Ok _ -> failwith "Flat film received a fitted circle."

    match CircleRefinement.refine image 40.0 25.0 25.0 with
    | Error _ -> ()
    | Ok _ -> failwith "A scanner corner received a fitted circle."

/// Checks that global automatic detection uses the same refined edge rather than a low netOD threshold.
[<Fact>]
let ``Automatic legacy field detection rejects the halo diameter`` () =
    let image = legacyField ()

    let app = {
        Id = "40"
        Name = "40 mm"
        DiameterMm = 40.0
    }

    let candidates =
        Detection.refinedCandidates
            image
            {
                acquisition with
                    UnexposedRed = 110.0 * 257.0
            }
            [| app |]

    let fitted = Assert.Single candidates
    Assert.InRange(abs (fitted.X - 144.0) * image.MmPerPixelX, 0.0, 0.7)
    Assert.InRange(fitted.DiameterMm, 38.5, 41.5)

/// Ensures fitting a pending TIFF returns a measured centre without approving or changing the scan.
[<Fact>]
let ``Click to refine workflow uses the original pending film`` () =
    withDirectory (fun dir ->
        let store = Repository.Store(Path.Combine(dir, "qa.sqlite"))
        MachineConfiguration.seed store (Path.Combine(AppContext.BaseDirectory, "machines.json"))
        let machine = Assert.Single(store.Machines())
        let beam = machine.Beams[0]
        let app = beam.Applicators |> Array.find (fun a -> a.DiameterMm = 20.0)
        let path = Path.Combine(dir, "legacy.tif")
        writeTiff path (synthetic ())

        let draft =
            Workflow.importFilm store {
                FileName = "50kV_2cm016.tif"
                Base64 = Convert.ToBase64String(File.ReadAllBytes path)
                Acquisition = {
                    acquisition with
                        MachineId = machine.Id
                        BeamId = beam.Id
                        UnexposedRed = 0.0
                }
            }
            |> unwrap

        let candidate =
            Workflow.refineCenter store {
                DraftId = draft.Id
                ApplicatorId = app.Id
                X = 260.0
                Y = 260.0
            }
            |> unwrap

        Assert.InRange(candidate.X, 236.0, 244.0)
        Assert.InRange(candidate.Y, 276.0, 284.0)
        Assert.Empty(store.Fields())
        let retained, _, approved = store.GetDraft(draft.Id).Value
        Assert.False approved
        Assert.Equal<FieldSelection array>(draft.Selections, retained.Selections))