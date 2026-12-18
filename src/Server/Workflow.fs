module Workflow

open System
open System.IO
open System.Globalization
open Shared
open FsToolkit.ErrorHandling
open Repository

/// Validates the local machine and beam registration.
let private validateMachine (request: MachineRequest) = result {
    do!
        Result.requireTrue
            "Machine name and commissioned filter are required."
            (not (String.IsNullOrWhiteSpace request.Name)
             && not (String.IsNullOrWhiteSpace request.Filter))

    do!
        Result.requireTrue
            "Enter a kilovoltage energy between 10 and 300 kVp."
            (request.Kvp >= 10 && request.Kvp <= 300)

    do!
        Result.requireTrue
            "Enter unique circular applicator diameters between 10 and 200 mm."
            (request.DiametersMm.Length > 0
             && request.DiametersMm.Length <= 20
             && request.DiametersMm
                |> Array.forall (fun d -> Double.IsFinite d && d >= 10.0 && d <= 200.0)
             && (Array.distinct request.DiametersMm).Length = request.DiametersMm.Length)
}

/// Creates the registered beam and circular applicators at the I/O boundary.
let private beamFrom (request: MachineRequest) = {
    Id = newId ()
    Kvp = request.Kvp
    Filter = request.Filter.Trim()
    Applicators =
        request.DiametersMm
        |> Array.sort
        |> Array.map (fun d -> {
            Id = newId ()
            Name = sprintf "%g mm" d
            DiameterMm = d
        })
}

/// Creates a new local machine catalog entry.
let register (store: Store) request = result {
    do! validateMachine request

    do!
        Result.requireTrue
            "Machine name already exists."
            (store.Machines()
             |> Array.forall (fun m ->
                 not (String.Equals(m.Name, request.Name.Trim(), StringComparison.OrdinalIgnoreCase))))

    let machine = {
        Id = newId ()
        Name = request.Name.Trim()
        Verified = true
        Beams = [| beamFrom request |]
    }

    store.PutMachine machine
    return machine
}

/// Adds a distinct commissioned energy/filter combination.
let addBeam (store: Store) (machineId, request) = result {
    do! validateMachine request

    let! machine =
        store.Machines()
        |> Array.tryFind (fun m -> m.Id = machineId)
        |> Result.requireSome "Machine not found."

    do!
        Result.requireTrue
            "This energy/filter combination already exists."
            (machine.Beams
             |> Array.forall (fun b ->
                 b.Kvp <> request.Kvp
                 || not (String.Equals(b.Filter, request.Filter.Trim(), StringComparison.OrdinalIgnoreCase))))

    let revised = {
        machine with
            Beams = Array.append machine.Beams [| beamFrom request |]
    }

    store.PutMachine revised
    return revised
}

/// Resolves acquisition identifiers against the registered catalog.
let private combination (store: Store) (acq: Acquisition) = result {
    let! machine =
        store.Machines()
        |> Array.tryFind (fun m -> m.Id = acq.MachineId)
        |> Result.requireSome "Select a registered machine."

    let! beam =
        machine.Beams
        |> Array.tryFind (fun b -> b.Id = acq.BeamId)
        |> Result.requireSome "Select a commissioned energy/filter combination."

    return machine, beam
}

/// Validates metadata before an original TIFF is retained.
let validateAcquisition (acq: Acquisition) = result {
    let validDate =
        match
            DateOnly.TryParseExact(acq.MeasurementDate, "yyyy-MM-dd", CultureInfo.InvariantCulture, DateTimeStyles.None)
        with
        | true, date -> date <= DateOnly.FromDateTime(DateTime.Today)
        | false, _ -> false

    do! Result.requireTrue "Enter a valid measurement date (not in the future)." validDate

    do!
        Result.requireTrue
            "Operator and reproducible protocol ID are required."
            (not (String.IsNullOrWhiteSpace acq.Operator)
             && not (String.IsNullOrWhiteSpace acq.ProtocolId))

    do!
        Result.requireTrue
            "Enter an unexposed red-channel value between 1 and 65534, or select a reference region after upload."
            (Double.IsFinite acq.UnexposedRed
             && acq.UnexposedRed >= 0.0
             && acq.UnexposedRed < 65535.0)

    do!
        Result.requireTrue
            "Depth must be finite and between 0 and 100 mm."
            (Double.IsFinite acq.DepthMm && acq.DepthMm >= 0.0 && acq.DepthMm <= 100.0)

    do!
        Result.requireTrue
            "Select the anode–cathode orientation."
            (acq.AnodeCathodeAxis = "LR"
             || acq.AnodeCathodeAxis = "TG"
             || acq.AnodeCathodeAxis = "Unknown")

    do!
        Result.requireTrue
            "Detection threshold must be positive."
            (Double.IsFinite acq.DetectionNetOd
             && acq.DetectionNetOd > 0.0
             && acq.DetectionNetOd <= 3.0)

    do! Analysis.validateCalibration acq.Calibration

    do!
        Result.requireTrue
            "A calibration ID is required for dose conversion."
            (acq.Calibration.Length = 0 || not (String.IsNullOrWhiteSpace acq.CalibrationId))
}

/// Decodes a TIFF from retained bytes through a short-lived private file.
let private decode dpiOverride (raw: byte array) =
    let path = Path.Combine(Path.GetTempPath(), newId () + ".tif")

    try
        File.WriteAllBytes(path, raw)
        FilmImage.readWithDpi dpiOverride path
    finally
        if File.Exists path then
            File.Delete path

/// Restricts individually named historical TIFFs to their nominal applicator.
let private expectedApplicators fileName (beam: Beam) =
    match HistoricalNaming.tryMeasurement fileName with
    | Some(kvp, diameter) when beam.Kvp = kvp ->
        beam.Applicators
        |> Array.filter (fun a -> abs (a.DiameterMm - diameter) < 0.001)
    | _ -> beam.Applicators

/// Proposes contrast-edge fitted geometry independently of the unirradiated reference.
let private detect (image: FilmImage.Image) (beam: Beam) (acq: Acquisition) fileName =
    let apps = expectedApplicators fileName beam
    let candidates = Detection.refinedCandidates image acq apps
    let selections = Detection.propose apps candidates
    candidates, selections, [||]

/// Fits a selected applicator from an approximate interior click on its retained original TIFF.
let refineCenter (store: Store) (request: RefineRequest) = result {
    let! draft, raw, approved = store.GetDraft request.DraftId |> Result.requireSome "Scan draft not found."
    do! Result.requireTrue "Approved scans cannot be changed." (not approved)
    let! _, beam = combination store draft.Acquisition

    let! app =
        beam.Applicators
        |> Array.tryFind (fun a -> a.Id = request.ApplicatorId)
        |> Result.requireSome "Select an applicator."

    let! image = decode draft.Acquisition.DpiOverride raw
    return! CircleRefinement.refine image app.DiameterMm request.X request.Y
}

/// Imports an original scan and proposes matches; it creates no approved results.
let importFilm (store: Store) (request: ImportRequest) = result {
    do! validateAcquisition request.Acquisition
    let! _, beam = combination store request.Acquisition
    let fileName = Path.GetFileName request.FileName

    do!
        Result.requireTrue
            "Upload a .tif or .tiff file."
            (fileName.EndsWith(".tif", StringComparison.OrdinalIgnoreCase)
             || fileName.EndsWith(".tiff", StringComparison.OrdinalIgnoreCase))

    do!
        Result.requireTrue
            "TIFF exceeds the 100 MiB upload limit."
            (request.Base64.Length <= (FilmImage.maxBytes + 2) / 3 * 4)

    let raw = Convert.FromBase64String request.Base64
    do! Result.requireTrue "TIFF exceeds the 100 MiB upload limit." (raw.Length > 0 && raw.Length <= FilmImage.maxBytes)
    let! image = decode request.Acquisition.DpiOverride raw

    let acquisition = {
        request.Acquisition with
            ReferenceRegion = None
            ReferenceSd = None
            ReferenceSource =
                (if request.Acquisition.UnexposedRed > 0.0 then
                     "Manually entered red mean"
                 else
                     "Not selected")
    }

    let candidates, selections, warnings = detect image beam acquisition fileName

    let draft = {
        Id = newId ()
        FileName = fileName
        Width = image.Width
        Height = image.Height
        MmPerPixelX = image.MmPerPixelX
        MmPerPixelY = image.MmPerPixelY
        Preview = image.Preview
        Format = image.Format
        ReferenceFilm = None
        Acquisition = acquisition
        Candidates = candidates
        Selections = selections
        Warnings = warnings
    }

    store.CreateDraft(draft, raw)
    return draft
}

/// Retains an optional separately scanned unirradiated film for the whole import.
let uploadReference (store: Store) (request: ReferenceUpload) = result {
    let! draft, _, approved = store.GetDraft request.DraftId |> Result.requireSome "Scan draft not found."
    do! Result.requireTrue "Approved scans cannot be changed." (not approved)
    let fileName = Path.GetFileName request.FileName

    do!
        Result.requireTrue
            "Select an unirradiated .tif or .tiff file."
            (fileName.EndsWith(".tif", StringComparison.OrdinalIgnoreCase)
             || fileName.EndsWith(".tiff", StringComparison.OrdinalIgnoreCase))

    do! Result.requireTrue "Reference TIFF exceeds 100 MiB." (request.Base64.Length <= (FilmImage.maxBytes + 2) / 3 * 4)
    let raw = Convert.FromBase64String request.Base64
    do! Result.requireTrue "Reference TIFF exceeds 100 MiB." (raw.Length > 0 && raw.Length <= FilmImage.maxBytes)
    let! image = decode draft.Acquisition.DpiOverride raw

    do!
        Result.requireTrue
            "Reference and measurement TIFFs must use the same bit depth and channel count."
            (image.Format.BitsPerChannel = draft.Format.BitsPerChannel
             && image.Format.ChannelCount = draft.Format.ChannelCount)

    let reference = {
        FileName = fileName
        Preview = image.Preview
        Width = image.Width
        Height = image.Height
        Format = image.Format
    }

    let acq = {
        draft.Acquisition with
            UnexposedRed = 0.0
            ReferenceRegion = None
            ReferenceSd = None
            ReferenceSource = "Not selected"
    }

    let revised = {
        draft with
            Acquisition = acq
            ReferenceFilm = Some reference
            Warnings = [||]
    }

    do! Result.requireTrue "Draft no longer pending." (store.PutReferenceFilm(revised, raw))
    return revised
}

/// Measures a 2 mm square unexposed-film ROI, then repeats detection.
let setReference (store: Store) (request: ReferenceRequest) = result {
    let! draft, raw, approved = store.GetDraft request.DraftId |> Result.requireSome "Scan draft not found."
    do! Result.requireTrue "Approved scans cannot be changed." (not approved)

    let! referenceRaw =
        if request.Dedicated then
            store.ReferenceBytes draft.Id
            |> Result.requireSome "No dedicated reference TIFF has been uploaded."
        else
            Ok raw

    let! image = decode draft.Acquisition.DpiOverride referenceRaw

    do!
        Result.requireTrue
            "Invalid reference center."
            (Double.IsFinite request.X
             && Double.IsFinite request.Y
             && request.X > 0.0
             && request.Y > 0.0
             && request.X < float image.Width
             && request.Y < float image.Height)

    let x1, x2 =
        int (ceil (request.X - 1.0 / image.MmPerPixelX)), int (floor (request.X + 1.0 / image.MmPerPixelX))

    let y1, y2 =
        int (ceil (request.Y - 1.0 / image.MmPerPixelY)), int (floor (request.Y + 1.0 / image.MmPerPixelY))

    do!
        Result.requireTrue
            "Reference ROI must lie completely inside the image."
            (x1 >= 0 && y1 >= 0 && x2 < image.Width && y2 < image.Height)

    do! Result.requireTrue "Reference ROI is smaller than one pixel. Choose a different center." (x1 <= x2 && y1 <= y2)

    let values = [|
        for y in y1..y2 do
            for x in x1..x2 do
                yield float image.Red[y * image.Width + x]
    |]

    do!
        Result.requireTrue
            "Reference ROI contains saturated pixels."
            (values |> Array.forall (fun n -> n > 0.0 && n < 65535.0))

    let mean = Array.average values
    let sd = sqrt (values |> Array.averageBy (fun n -> (n - mean) * (n - mean)))

    do!
        Result.requireTrue
            "Reference ROI varies by more than 2% (SD/mean). Select homogeneous unexposed film."
            (sd / mean <= 0.02)

    let source =
        if request.Dedicated then
            "Dedicated unirradiated TIFF: " + draft.ReferenceFilm.Value.FileName
        else
            "Unexposed region in measurement TIFF"

    let acq = {
        draft.Acquisition with
            UnexposedRed = mean
            ReferenceRegion = Some(request.X, request.Y)
            ReferenceSd = Some sd
            ReferenceSource = source
    }

    let revised = {
        draft with
            Acquisition = acq
            Warnings = [||]
    }

    do! Result.requireTrue "Draft no longer pending." (store.UpdateDraft revised)
    return revised
}

/// Checks the identity of comparable measurement series including acquisition conditions.
let sameSeries (a: FieldResult) (b: FieldResult) =
    let x, y = a.Acquisition, b.Acquisition

    x.MachineId = y.MachineId
    && x.BeamId = y.BeamId
    && a.Applicator.Id = b.Applicator.Id
    && abs (x.DepthMm - y.DepthMm) < 1e-8
    && x.AtNominalFsd = y.AtNominalFsd
    && x.ProtocolId = y.ProtocolId
    && x.AnodeCathodeAxis = y.AnodeCathodeAxis
    && x.CalibrationId = y.CalibrationId
    && x.Calibration = y.Calibration
    && a.DoseCalibrated = b.DoseCalibrated
    && a.AlgorithmVersion = b.AlgorithmVersion

/// Resolves the latest eligible baseline on or before a measurement date.
let evaluate (fields: FieldResult array) (baselines: Baseline array) (field: FieldResult) =
    let own = baselines |> Array.tryFind (fun b -> b.FieldId = field.Id)

    let reference =
        baselines
        |> Array.choose (fun b -> fields |> Array.tryFind (fun f -> f.Id = b.FieldId))
        |> Array.filter (fun f ->
            sameSeries f field
            && f.Acquisition.MeasurementDate <= field.Acquisition.MeasurementDate)
        |> Array.sortByDescending (fun f -> f.Acquisition.MeasurementDate)
        |> Array.tryHead

    let comparison, note =
        match reference with
        | None -> None, "No date-effective baseline for this measurement series."
        | Some f when f.Id = field.Id -> None, "Approved reference measurement."
        | Some f ->
            match
                Analysis.difference field.Applicator.DiameterMm field.LR.Profile f.LR.Profile,
                Analysis.difference field.Applicator.DiameterMm field.TG.Profile f.TG.Profile
            with
            | Some lr, Some tg ->
                Some {
                    ReferenceId = f.Id
                    ReferenceDate = f.Acquisition.MeasurementDate
                    ReferenceLegacy = f.Format.LegacyReasons.Length > 0
                    LRMaxDifference = lr
                    TGMaxDifference = tg
                    ReferenceLR = f.LR.Profile
                    ReferenceTG = f.TG.Profile
                },
                "Compared with date-effective approved baseline."
            | _ -> None, "Profile sampling grids are incompatible."

    {
        Field = field
        Baseline = own
        Comparison = comparison
        ComparisonNote = note
    }

/// Reads all historic results and resolves baseline comparisons at read time.
let workspace (store: Store) =
    let fields, baselines = store.Fields(), store.Baselines()

    {
        Machines = store.Machines()
        History =
            fields
            |> Array.map (evaluate fields baselines)
            |> Array.sortByDescending (fun e -> e.Field.Acquisition.MeasurementDate, e.Field.ImportedUtc)
    }

/// Evaluates reviewed fields on the original image with server-side validation.
let private analyzeReview (store: Store) (request: ReviewRequest) = result {
    let! draft, raw, approved = store.GetDraft request.DraftId |> Result.requireSome "Scan draft not found."
    do! Result.requireTrue "Scan is already approved." (not approved)
    do! Result.requireTrue "Establish the unexposed film reference first." (draft.Acquisition.UnexposedRed > 0.0)
    let! machine, beam = combination store draft.Acquisition

    do!
        Result.requireTrue
            "Assign at least one field, with unique commissioned applicators."
            (request.Selections.Length > 0
             && request.Selections.Length <= beam.Applicators.Length
             && (request.Selections
                 |> Array.map (fun s -> s.ApplicatorId)
                 |> Array.distinct
                 |> Array.length) = request.Selections.Length)

    let! image = decode draft.Acquisition.DpiOverride raw
    let fields = ResizeArray<FieldResult>()
    // Retain original measurement metadata and annotate any legacy dedicated reference.
    let format =
        match draft.ReferenceFilm with
        | Some reference when draft.Acquisition.ReferenceSource.StartsWith("Dedicated unirradiated TIFF") ->
            let reasons = [|
                yield!
                    reference.Format.LegacyReasons
                    |> Array.map (fun reason -> "Reference: " + reason)
                if
                    abs (reference.Format.EffectiveDpiX / image.Format.EffectiveDpiX - 1.0) > 0.01
                    || abs (reference.Format.EffectiveDpiY / image.Format.EffectiveDpiY - 1.0) > 0.01
                then
                    yield "Reference DPI differs from measurement DPI"
            |]

            {
                image.Format with
                    LegacyReasons = Array.append image.Format.LegacyReasons reasons
            }
        | _ -> image.Format

    for selection in request.Selections do
        let! app =
            beam.Applicators
            |> Array.tryFind (fun a -> a.Id = selection.ApplicatorId)
            |> Result.requireSome "Unknown applicator."
        // Separate irradiations must not overlap inside their nominal radii.
        do!
            Result.requireTrue
                "Reviewed nominal field circles overlap."
                (request.Selections
                 |> Array.forall (fun other ->
                     if other.ApplicatorId = selection.ApplicatorId then
                         true
                     else
                         match beam.Applicators |> Array.tryFind (fun a -> a.Id = other.ApplicatorId) with
                         | None -> false
                         | Some oa ->
                             let dx = (selection.X - other.X) * image.MmPerPixelX
                             let dy = (selection.Y - other.Y) * image.MmPerPixelY
                             sqrt (dx * dx + dy * dy) >= (app.DiameterMm + oa.DiameterMm) / 2.0))

        let! center, lr, tg =
            Analysis.analyze image draft.Acquisition selection app
            |> Result.mapError (fun e -> app.Name + ": " + e)

        fields.Add {
            Id = newId ()
            ScanId = draft.Id
            Applicator = app
            CenterX = selection.X
            CenterY = selection.Y
            CenterResponse = center
            LR = lr
            TG = tg
            DoseCalibrated = draft.Acquisition.Calibration.Length > 0
            AlgorithmVersion = Policy.algorithmVersion
            Acquisition = draft.Acquisition
            MachineName = machine.Name
            BeamLabel = sprintf "%d kVp · %s" beam.Kvp beam.Filter
            BeamKvp = beam.Kvp
            FileName = draft.FileName
            ImportedUtc = DateTime.UtcNow.ToString("O")
            MppgAnnualProfile = Policy.isAnnualProfile machine beam app
            VerifiedMachine = machine.Verified
            Format = format
        }

    return
        {
            draft with
                Selections = request.Selections
        },
        fields.ToArray()
}

/// Returns a preview evaluation without persisting results.
let review (store: Store) request = result {
    let! draft, fields = analyzeReview store request
    let historic, baselines = store.Fields(), store.Baselines()

    return {
        Draft = draft
        Fields = fields |> Array.map (evaluate historic baselines)
    }
}

/// Recomputes and atomically persists the reviewed fields.
let save (store: Store) request = result {
    let! draft, fields = analyzeReview store request
    do! store.Commit(draft, fields)
    let historic, baselines = store.Fields(), store.Baselines()

    return {
        Draft = draft
        Fields = fields |> Array.map (evaluate historic baselines)
    }
}

/// Loads a saved scan and its current date-effective comparisons.
let getScan (store: Store) id = result {
    let! draft = store.GetScan id |> Result.requireSome "Approved scan not found."
    let historic, baselines = store.Fields(), store.Baselines()

    return {
        Draft = draft
        Fields =
            historic
            |> Array.filter (fun f -> f.ScanId = id)
            |> Array.map (evaluate historic baselines)
    }
}

/// Designates an independently reviewed, dose-calibrated result as a baseline.
let approve (store: Store) (request: BaselineRequest) = result {
    do! Result.requireTrue "Baseline approver is required." (not (String.IsNullOrWhiteSpace request.ApprovedBy))
    let fields, baselines = store.Fields(), store.Baselines()

    let! field =
        fields
        |> Array.tryFind (fun f -> f.Id = request.FieldId)
        |> Result.requireSome "Approved measurement not found."

    do!
        Result.requireTrue
            "Baseline needs verified machine and confirmed orientation. Uncalibrated baselines are screening only."
            (field.VerifiedMachine && field.Acquisition.AnodeCathodeAxis <> "Unknown")

    do!
        Result.requireTrue
            "An approved baseline already exists for this series and date."
            (baselines
             |> Array.forall (fun b ->
                 fields
                 |> Array.forall (fun f ->
                     f.Id <> b.FieldId
                     || not (
                         sameSeries f field
                         && f.Acquisition.MeasurementDate = field.Acquisition.MeasurementDate
                     ))))

    do!
        Result.requireTrue
            "Baseline already designated."
            (store.Approve {
                FieldId = field.Id
                ApprovedBy = request.ApprovedBy.Trim()
                ApprovedUtc = DateTime.UtcNow.ToString("O")
            })

    return workspace store
}

/// Revokes a baseline and resolves the remaining date-effective comparisons.
let clearBaseline (store: Store) fieldId = result {
    do! Result.requireTrue "Baseline no longer exists." (store.ClearBaseline fieldId)
    return workspace store
}

/// Deletes a saved measurement and resolves comparisons without deleted references.
let deleteField (store: Store) fieldId = result {
    do! store.DeleteField fieldId
    return workspace store
}