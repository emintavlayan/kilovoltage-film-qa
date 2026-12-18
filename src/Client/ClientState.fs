module ClientState

open System
open Elmish
open SAFE
open Shared
open Feliz
open Fable.Core
open Fable.Core.JsInterop

type Page =
    | Import
    | History
    | Machines
    | Methods

type ImportForm = {
    MachineId: string
    BeamId: string
    Date: string
    Operator: string
    Depth: string
    AtFsd: bool
    Protocol: string
    Reference: string
    DpiOverride: string
    CalibrationId: string
    CalibrationText: string
    Threshold: string
    Orientation: string
    Notes: string
}

type CatalogForm = {
    MachineId: string
    Name: string
    Kvp: string
    Filter: string
    Diameters: string
}

/// Identifies the control that owns validation or an operation failure.
type FeedbackTarget =
    | WorkspaceLoad
    | ImportMachine
    | ImportBeam
    | ImportDate
    | ImportOperator
    | ImportProtocol
    | ImportDepth
    | ImportReference
    | ImportDpi
    | ImportThreshold
    | ImportCalibrationId
    | ImportCalibration
    | ImportFiles
    | CatalogName
    | CatalogEnergy
    | CatalogFilter
    | CatalogDiameters
    | CatalogRegister
    | CenterFit
    | ReferenceRoi
    | ReferenceFile
    | Profiles
    | SaveMeasurement
    | DiscardMeasurement
    | HistoryOpen of string
    | HistoryDelete of string
    | BaselineClear of string
    | BaselineApprover

type Model = {
    Page: Page
    Workspace: Workspace
    Busy: bool
    Errors: Map<FeedbackTarget, string>
    Operation: FeedbackTarget
    Form: ImportForm
    Catalog: CatalogForm
    File: obj option
    FileName: string
    PendingFiles: (obj * string) array
    BatchTotal: int
    BatchDone: int
    BlankFile: (obj * string) option
    BlankRegion: (float * float) option
    ManualCenters: bool
    Draft: Draft option
    Selections: FieldSelection array
    ActiveApplicator: string
    ReferenceMode: bool
    ReferenceErrorDedicated: bool
    Review: ScanDetail option
    Saved: bool
    HistoryMachine: string
    HistoryBeam: string
    HistoryApplicator: string
    ActiveField: string
    Approver: string
}

type Msg =
    | Navigate of Page
    | Loaded of Result<Workspace, string>
    | FormChanged of ImportForm
    | CatalogChanged of CatalogForm
    | Register
    | Registered of Result<Machine, string>
    | SelectedFiles of (obj * string) array
    | CancelQueue
    | SkipFile
    | Upload
    | Imported of Result<Draft, string>
    | SelectApplicator of string
    | ReferenceMode of bool
    | SetReference of bool * float * float
    | UploadReference of obj * string
    | ReferenceUploaded of (obj * string) * Result<Draft, string>
    | RefineCenter of string * float * float
    | CenterRefined of string * Result<Candidate, string>
    | Remove of string
    | ReviewFields
    | Reviewed of Result<ScanDetail, string>
    | Save
    | SavedScan of Result<ScanDetail, string>
    | Discard
    | Discarded of Result<unit, string>
    | HistoryFilter of string * string * string
    | OpenScan of string * string
    | ScanOpened of Result<ScanDetail, string>
    | FieldSelected of string
    | ApproverChanged of string
    | ApproveBaseline
    | BaselineApproved of Result<Workspace, string>
    | ClearBaseline of string
    | DeleteField of string
    | HistoryChanged of Result<Workspace, string>
    | Failed of string

let api = Api.makeProxy<IQaApi> ()

/// Calculates local calendar date rather than UTC date for historic imports.
[<Emit("new Date().toLocaleDateString('sv-SE')")>]
let today () : string = jsNative

/// Gets the first uploaded file from the browser input event.
[<Emit("$0.target.files && $0.target.files[0]")>]
let firstFile (e: Browser.Types.Event) : obj = jsNative

/// Reads all selected browser files, including a historical folder selection.
[<Emit("Array.from($0.target.files || [])")>]
let selectedFiles (e: Browser.Types.Event) : obj array = jsNative

/// Gets the original browser file name.
[<Emit("$0.name")>]
let fileName (file: obj) : string = jsNative

/// Rejects oversized files and reads the original bytes as a base64 string.
[<Emit("new Promise((resolve,reject)=>{if($0.size>104857600){reject(new Error('TIFF exceeds 100 MiB'));return;}const r=new FileReader();r.onerror=()=>reject(new Error('Cannot read TIFF'));r.onload=()=>resolve(r.result.split(',')[1]);r.readAsDataURL($0);})")>]
let readFile (file: obj) : JS.Promise<string> = jsNative

/// Translates a preview click to its original image pixel coordinates.
[<Emit("(()=>{const r=$0.currentTarget.querySelector('svg').getBoundingClientRect();return [($0.clientX-r.left)/r.width*$1,($0.clientY-r.top)/r.height*$2];})()")>]
let clickPoint (e: Browser.Types.MouseEvent) (width: int) (height: int) : float array = jsNative

/// Downloads a UTF-8 CSV without contacting an external service.
[<Emit("(()=>{const u=URL.createObjectURL(new Blob([$1],{type:'text/csv;charset=utf-8'}));const a=document.createElement('a');a.href=u;a.download=$0;a.click();setTimeout(()=>URL.revokeObjectURL(u),1000);})()")>]
let downloadCsv (name: string) (csv: string) : unit = jsNative

/// Formats a numeric value with one decimal place.
let fmt (n: float) = sprintf "%.1f" n

/// Formats a floating-point coordinate for SVG.
let svgNum (n: float) = sprintf "%.3f" n

/// Parses decimal input, leaving validation errors for explicit form submission.
let number (text: string) =
    match Double.TryParse text with
    | true, n when not (Double.IsNaN n || Double.IsInfinity n) -> n
    | _ -> nan

/// Parses one calibration point per line using whitespace or comma separators.
let calibration (text: string) =
    if String.IsNullOrWhiteSpace text then
        Ok [||]
    else
        let lines = text.Split([| '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries)

        let points =
            lines
            |> Array.map (fun line ->
                let p = line.Split([| ' '; '\t'; ','; ';' |], StringSplitOptions.RemoveEmptyEntries)

                if p.Length = 2 then
                    Some {
                        NetOd = number p[0]
                        DoseGy = number p[1]
                    }
                else
                    None)

        if
            points
            |> Array.exists (fun p ->
                match p with
                | None -> true
                | Some a -> Double.IsNaN a.NetOd || Double.IsNaN a.DoseGy)
        then
            Error "Calibration must contain two numeric columns: netOD and Gy."
        else
            Ok(Array.choose id points)

/// Creates an acquisition from the editable import form.
let acquisition (form: ImportForm) =
    match calibration form.CalibrationText with
    | Error e -> Error e
    | Ok points ->
        if
            [
                number form.Depth
                (if String.IsNullOrWhiteSpace form.Reference then
                     0.0
                 else
                     number form.Reference)
                number form.Threshold
                (if String.IsNullOrWhiteSpace form.DpiOverride then
                     300.0
                 else
                     number form.DpiOverride)
            ]
            |> List.exists Double.IsNaN
        then
            Error "Enter valid numeric depth, unexposed red value and threshold."
        else
            Ok {
                MachineId = form.MachineId
                BeamId = form.BeamId
                MeasurementDate = form.Date
                Operator = form.Operator
                DepthMm = number form.Depth
                AtNominalFsd = form.AtFsd
                ProtocolId = form.Protocol
                UnexposedRed =
                    (if String.IsNullOrWhiteSpace form.Reference then
                         0.0
                     else
                         number form.Reference)
                ReferenceRegion = None
                ReferenceSd = None
                ReferenceSource = "Not selected"
                DpiOverride =
                    (if String.IsNullOrWhiteSpace form.DpiOverride then
                         None
                     else
                         Some(number form.DpiOverride))
                Calibration = points
                CalibrationId = form.CalibrationId
                DetectionNetOd = number form.Threshold
                AnodeCathodeAxis = form.Orientation
                Notes = form.Notes
            }

/// Starts an asynchronous SAFE API call with transport error handling.
let call operation arg message =
    Cmd.OfAsync.either operation arg message (fun e -> Failed e.Message)

/// Creates the first application state and loads the database.
let init () =
    {
        Page = Import
        Workspace = { Machines = [||]; History = [||] }
        Busy = true
        Errors = Map.empty
        Operation = WorkspaceLoad
        Form = {
            MachineId = ""
            BeamId = ""
            Date = today ()
            Operator = ""
            Depth = "0"
            AtFsd = false
            Protocol = ""
            Reference = ""
            DpiOverride = ""
            CalibrationId = ""
            CalibrationText = ""
            Threshold = "0.05"
            Orientation = "Unknown"
            Notes = ""
        }
        Catalog = {
            MachineId = ""
            Name = ""
            Kvp = ""
            Filter = ""
            Diameters = "20, 30, 40, 60"
        }
        File = None
        FileName = ""
        PendingFiles = [||]
        BatchTotal = 0
        BatchDone = 0
        BlankFile = None
        BlankRegion = None
        ManualCenters = false
        Draft = None
        Selections = [||]
        ActiveApplicator = ""
        ReferenceMode = false
        ReferenceErrorDedicated = false
        Review = None
        Saved = false

        HistoryMachine = ""
        HistoryBeam = ""
        HistoryApplicator = ""
        ActiveField = ""
        Approver = ""
    },
    call api.load () Loaded

/// Retrieves the feedback displayed directly below a control.
let feedback target (m: Model) =
    m.Errors |> Map.tryFind target |> Option.defaultValue ""

/// Records a failure on its owning control instead of shifting the page.
let failureAt target m message =
    {
        m with
            Busy = false
            Errors = Map.add target message m.Errors
    },
    Cmd.none

/// Records an operation failure without discarding reviewed inputs.
let failure m message = failureAt m.Operation m message

/// Starts an operation and clears only its obsolete feedback.
let working target m = {
    m with
        Busy = true
        Operation = target
        Errors = Map.remove target m.Errors
}

/// Tests a numeric input against the same finite bounds as the server.
let private between low high value =
    let n = number value
    not (Double.IsNaN n) && n >= low && n <= high

/// Validates editable acquisition fields independently, without a network request.
let validateImport currentDate (form: ImportForm) =
    [
        if String.IsNullOrWhiteSpace form.Date || form.Date > currentDate then
            ImportDate, "Enter a measurement date, not in the future."
        if String.IsNullOrWhiteSpace form.Operator then
            ImportOperator, "Enter the operator."
        if String.IsNullOrWhiteSpace form.Protocol then
            ImportProtocol, "Enter the acquisition protocol."
        if not (between 0.0 100.0 form.Depth) then
            ImportDepth, "Enter a depth from 0 to 100 mm."
        if
            not (String.IsNullOrWhiteSpace form.Reference)
            && not (number form.Reference >= 0.0 && number form.Reference < 65535.0)
        then
            ImportReference, "Enter a value between 0 and 65535 (exclusive upper limit)."
        if
            not (String.IsNullOrWhiteSpace form.DpiOverride)
            && not (between 10.0 2400.0 form.DpiOverride)
        then
            ImportDpi, "Enter DPI between 10 and 2400."
        if not (number form.Threshold > 0.0 && number form.Threshold <= 3.0) then
            ImportThreshold, "Enter a positive threshold up to 3."
        match calibration form.CalibrationText with
        | Error _ -> ImportCalibration, "Enter two numeric columns: netOD and Gy."
        | Ok points when points.Length > 0 ->
            if
                points.Length < 2
                || points[0].NetOd <> 0.0
                || points[0].DoseGy <> 0.0
                || (points
                    |> Array.pairwise
                    |> Array.exists (fun (a, b) -> b.NetOd <= a.NetOd || b.DoseGy <= a.DoseGy))
            then
                ImportCalibration, "Start at 0,0; both columns must increase."

            if String.IsNullOrWhiteSpace form.CalibrationId then
                ImportCalibrationId, "Enter the calibration ID."
        | Ok _ -> ()
    ]
    |> Map.ofList

/// Validates the catalog fields without creating a machine.
let validateCatalog (form: CatalogForm) =
    let diameters =
        form.Diameters.Split([| ','; ';'; ' ' |], StringSplitOptions.RemoveEmptyEntries)
        |> Array.map number

    [
        if form.MachineId = "" && String.IsNullOrWhiteSpace form.Name then
            CatalogName, "Enter the machine name."
        match Int32.TryParse form.Kvp with
        | true, kvp when kvp >= 10 && kvp <= 300 -> ()
        | _ -> CatalogEnergy, "Enter a whole number from 10 to 300 kVp."
        if String.IsNullOrWhiteSpace form.Filter then
            CatalogFilter, "Enter the filter."
        if
            diameters.Length = 0
            || diameters.Length > 20
            || diameters.Length <> (Array.distinct diameters).Length
            || (diameters |> Array.exists (fun d -> Double.IsNaN d || d < 10.0 || d > 200.0))
        then
            CatalogDiameters, "Enter unique diameters from 10 to 200 mm."
    ]
    |> Map.ofList

/// Refreshes only edited fields and previously invalid fields, not untouched required inputs.
let private editErrors keys (validation: Map<FeedbackTarget, string>) errors =
    keys
    |> List.fold
        (fun state key ->
            match Map.tryFind key validation with
            | Some message -> Map.add key message state
            | None -> Map.remove key state)
        errors

/// Returns validation targets for changed acquisition inputs.
let private importEdits (oldForm: ImportForm) (newForm: ImportForm) = [
    if oldForm.MachineId <> newForm.MachineId then
        yield ImportMachine
        yield ImportBeam
        yield ImportFiles
    if oldForm.BeamId <> newForm.BeamId then
        yield ImportBeam
    if oldForm.Date <> newForm.Date then
        yield ImportDate
    if oldForm.Operator <> newForm.Operator then
        yield ImportOperator
    if oldForm.Protocol <> newForm.Protocol then
        yield ImportProtocol
    if oldForm.Depth <> newForm.Depth then
        yield ImportDepth
    if oldForm.Reference <> newForm.Reference then
        yield ImportReference
    if oldForm.DpiOverride <> newForm.DpiOverride then
        yield ImportDpi
    if oldForm.Threshold <> newForm.Threshold then
        yield ImportThreshold
    if oldForm.CalibrationId <> newForm.CalibrationId then
        yield ImportCalibrationId
    if oldForm.CalibrationText <> newForm.CalibrationText then
        yield ImportCalibration
        yield ImportCalibrationId
]

/// Returns validation targets for changed machine configuration inputs.
let private catalogEdits (oldForm: CatalogForm) (newForm: CatalogForm) = [
    if oldForm.MachineId <> newForm.MachineId || oldForm.Name <> newForm.Name then
        CatalogName
    if oldForm.Kvp <> newForm.Kvp then
        CatalogEnergy
    if oldForm.Filter <> newForm.Filter then
        CatalogFilter
    if oldForm.Diameters <> newForm.Diameters then
        CatalogDiameters
]

/// Chooses the appropriate default acquisition machine and beam.
let defaultForm (workspace: Workspace) (form: ImportForm) =
    if workspace.Machines |> Array.exists (fun m -> m.Id = form.MachineId) then
        form
    else
        match Array.tryHead workspace.Machines with
        | None -> form
        | Some m -> {
            form with
                MachineId = m.Id
                BeamId = m.Beams[0].Id
          }

/// Resolves historical file identity from the selected machine.
let historicalIdentity (workspace: Workspace) machineId name =
    match workspace.Machines |> Array.tryFind (fun m -> m.Id = machineId) with
    | None -> Error "Select a machine."
    | Some machine -> HistoricalNaming.resolve machine name

/// Uses a named historical film's energy instead of the selected single-scan beam.
let acquisitionForFile (m: Model) (acq: Acquisition) name =
    if HistoricalNaming.tryMeasurement name |> Option.isSome then
        historicalIdentity m.Workspace acq.MachineId name
        |> Result.map (fun (beam, _) -> { acq with BeamId = beam.Id })
    else
        Ok acq

/// Attaches the one batch reference and reuses the already selected reference region.
let attachBlank (m: Model) (draft: Draft) = async {
    match m.BlankFile with
    | None -> return Ok draft
    | Some(file, name) ->
        let! bytes = readFile file |> Async.AwaitPromise

        let! attached =
            api.uploadReference {
                DraftId = draft.Id
                FileName = name
                Base64 = bytes
            }

        match attached with
        | Error e -> return Ok { draft with Warnings = [| e |] }
        | Ok revised ->
            match m.BlankRegion with
            | None -> return Ok revised
            | Some(x, y) ->
                let! measured =
                    api.setReference {
                        DraftId = draft.Id
                        X = x
                        Y = y
                        Dedicated = true
                    }

                match measured with
                | Ok d -> return Ok d
                | Error e -> return Ok { revised with Warnings = [| e |] }
}

/// Starts analysis automatically whenever a reference and at least one center exist.
let autoReview (m: Model) =
    match m.Draft with
    | Some d when d.Acquisition.UnexposedRed > 0.0 && m.Selections.Length > 0 -> m, Cmd.ofMsg ReviewFields
    | _ -> m, Cmd.none

/// Moves to the next individually named TIFF after saving or skipping the current scan.
let nextFile (m: Model) =
    match Array.tryHead m.PendingFiles with
    | Some(file, name) ->
        {
            m with
                File = Some file
                FileName = name
                PendingFiles = m.PendingFiles[1..]
                BatchDone = m.BatchDone + 1
                Draft = None
                Review = None
                Selections = [||]
                ManualCenters = false
                Busy = false
                Errors = Map.empty
                Saved = false
                ReferenceMode = false
                Page = Import
        },
        Cmd.ofMsg Upload
    | None ->
        {
            m with
                PendingFiles = [||]
                BatchTotal = 0
                BatchDone = 0
                BlankFile = None
                BlankRegion = None
                File = None
                FileName = ""
                Busy = true
        },
        call api.load () Loaded

/// Refreshes comparisons and removes any deleted fields from an open saved evaluation.
let refreshHistory (workspace: Workspace) (m: Model) =
    let review =
        if not m.Saved then
            m.Review
        else
            m.Review
            |> Option.bind (fun r ->
                let fields =
                    workspace.History |> Array.filter (fun e -> e.Field.ScanId = r.Draft.Id)

                if Array.isEmpty fields then
                    None
                else
                    let draft = {
                        r.Draft with
                            Selections =
                                r.Draft.Selections
                                |> Array.filter (fun selection ->
                                    fields |> Array.exists (fun e -> e.Field.Applicator.Id = selection.ApplicatorId))
                    }

                    Some { Draft = draft; Fields = fields })

    let activeField =
        match review with
        | Some r when r.Fields |> Array.exists (fun e -> e.Field.Id = m.ActiveField) -> m.ActiveField
        | Some r ->
            r.Fields
            |> Array.tryHead
            |> Option.map (fun e -> e.Field.Id)
            |> Option.defaultValue ""
        | None -> ""

    {
        m with
            Workspace = workspace
            Review = review
            ActiveField = activeField
            Saved = m.Saved && review.IsSome
            Busy = false
            Errors = Map.empty
            Approver = ""
    }

/// Updates the Elmish state and performs effects only at the API boundary.
let update msg m =
    match msg with
    | Failed e -> failure m e
    | Navigate page ->
        if m.Page = page then
            m, Cmd.none
        else
            {
                m with
                    Page = page
                    Errors = Map.empty
                    Review = None
                    Saved = false

            }
            |> fun revised ->
                if page = Import && revised.Draft.IsSome then
                    autoReview revised
                else
                    revised, Cmd.none
    | Loaded(Ok w) ->
        {
            m with
                Workspace = w
                Form = defaultForm w m.Form
                Busy = false
        },
        Cmd.none
    | Loaded(Error e) -> failureAt WorkspaceLoad m e
    | FormChanged form ->
        let errors =
            editErrors (importEdits m.Form form) (validateImport (today ()) form) m.Errors

        { m with Form = form; Errors = errors }, Cmd.none
    | CatalogChanged catalog ->
        let errors =
            editErrors (catalogEdits m.Catalog catalog) (validateCatalog catalog) m.Errors

        {
            m with
                Catalog = catalog
                Errors = Map.remove CatalogRegister errors
        },
        Cmd.none
    | Register when not (Map.isEmpty (validateCatalog m.Catalog)) ->
        {
            m with
                Errors = validateCatalog m.Catalog
        },
        Cmd.none
    | Register ->
        let c = m.Catalog

        let diameters =
            c.Diameters.Split([| ','; ';'; ' ' |], StringSplitOptions.RemoveEmptyEntries)
            |> Array.map number

        match Int32.TryParse c.Kvp with
        | true, kvp when diameters |> Array.forall (Double.IsNaN >> not) ->
            let machineName =
                if c.MachineId = "" then
                    c.Name
                else
                    m.Workspace.Machines
                    |> Array.find (fun a -> a.Id = c.MachineId)
                    |> fun a -> a.Name

            let request = {
                Name = machineName
                Kvp = kvp
                Filter = c.Filter
                DiametersMm = diameters
            }

            if c.MachineId = "" then
                working CatalogRegister m, call api.registerMachine request Registered
            else
                working CatalogRegister m, call api.addBeam (c.MachineId, request) Registered
        | _ -> failureAt CatalogEnergy m "Enter a whole-number kVp and comma-separated diameters."
    | Registered(Error e) ->
        if e.Contains("Machine name") then
            failureAt CatalogName m e
        elif e.Contains("energy/filter") then
            failureAt CatalogEnergy m e
        else
            failureAt CatalogRegister m e
    | Registered(Ok machine) ->
        let machines =
            Array.append (m.Workspace.Machines |> Array.filter (fun a -> a.Id <> machine.Id)) [| machine |]

        {
            m with
                Workspace = { m.Workspace with Machines = machines }
                Form = {
                    m.Form with
                        MachineId = machine.Id
                        BeamId = machine.Beams[machine.Beams.Length - 1].Id
                }
                Busy = false
                Errors = Map.empty
                Catalog = {
                    m.Catalog with
                        MachineId = machine.Id
                        Filter = ""
                        Kvp = ""
                }
        },
        Cmd.none
    | SelectedFiles files ->
        let tiffs = files |> Array.filter (fun (_, name) -> HistoricalNaming.isTiff name)
        let blanks = tiffs |> Array.filter (fun (_, name) -> HistoricalNaming.isBlank name)

        let measurements =
            tiffs
            |> Array.filter (fun (_, name) -> not (HistoricalNaming.isBlank name))
            |> Array.sortBy (fun (_, name) -> HistoricalNaming.tryMeasurement name |> Option.defaultValue (0, 0.0))

        match measurements |> Array.tryHead with
        | None -> failureAt ImportFiles m "Select at least one measurement TIFF."
        | Some _ when blanks.Length > 1 -> failureAt ImportFiles m "Select only one unirradiated TIFF for the import."
        | Some(file, name) ->
            {
                m with
                    File = Some file
                    FileName = name
                    PendingFiles = measurements[1..]
                    BatchTotal = measurements.Length
                    BatchDone = 0
                    BlankFile = Array.tryHead blanks
                    BlankRegion = None
                    ManualCenters = false
                    Errors = Map.remove ImportFiles m.Errors
            },
            Cmd.none
    | SkipFile when m.Draft.IsNone && not m.Busy -> nextFile m
    | SkipFile -> m, Cmd.none
    | CancelQueue ->
        {
            m with
                File = None
                FileName = ""
                PendingFiles = [||]
                BatchTotal = 0
                BatchDone = 0
                BlankFile = None
                BlankRegion = None
                Errors = Map.empty
        },
        call api.load () Loaded
    | Upload ->
        let errors = validateImport (today ()) m.Form

        let errors =
            if m.File.IsNone then
                Map.add ImportFiles "Select a measurement TIFF." errors
            else
                errors

        let errors =
            if m.Form.MachineId = "" then
                Map.add ImportMachine "Select a machine." errors
            else
                errors

        let named = HistoricalNaming.tryMeasurement m.FileName |> Option.isSome

        let errors =
            if not named && m.Form.BeamId = "" then
                Map.add ImportBeam "Select an energy and filter." errors
            else
                errors

        if not (Map.isEmpty errors) then
            { m with Errors = errors }, Cmd.none
        else
            match m.File, acquisition m.Form with
            | None, _ -> failureAt ImportFiles m "Select a TIFF file."
            | _, Error e -> failureAt ImportFiles m e
            | Some file, Ok acq ->
                let names = Array.append [| m.FileName |] (m.PendingFiles |> Array.map snd)

                let invalid =
                    if m.BatchTotal > 1 then
                        names
                        |> Array.tryPick (fun name ->
                            match historicalIdentity m.Workspace acq.MachineId name with
                            | Ok _ -> None
                            | Error e -> Some e)
                    else
                        None

                match invalid, acquisitionForFile m acq m.FileName with
                | Some e, _
                | _, Error e -> failureAt ImportFiles m e
                | None, Ok acq ->
                    let upload () = async {
                        let! bytes = readFile file |> Async.AwaitPromise

                        let! imported =
                            api.importFilm {
                                FileName = m.FileName
                                Base64 = bytes
                                Acquisition = acq
                            }

                        match imported with
                        | Error e -> return Error e
                        | Ok draft -> return! attachBlank m draft
                    }

                    working ImportFiles m, call upload () Imported
    | Imported(Error e) ->
        let target =
            if m.Operation = ImportFiles && e.Contains("DPI") then
                ImportDpi
            else
                m.Operation

        failureAt target m e
    | Imported(Ok draft) ->
        let sameDraft = m.Draft |> Option.exists (fun d -> d.Id = draft.Id)

        let selections =
            if sameDraft && m.ManualCenters then
                m.Selections
            else
                draft.Selections

        let active =
            if sameDraft && m.ManualCenters && m.ActiveApplicator <> "" then
                m.ActiveApplicator
            else
                match selections |> Array.tryHead with
                | Some s -> s.ApplicatorId
                | None ->
                    match historicalIdentity m.Workspace draft.Acquisition.MachineId draft.FileName with
                    | Ok(_, app) -> app.Id
                    | Error _ ->
                        m.Workspace.Machines
                        |> Array.tryFind (fun machine -> machine.Id = draft.Acquisition.MachineId)
                        |> Option.bind (fun machine ->
                            machine.Beams |> Array.tryFind (fun beam -> beam.Id = draft.Acquisition.BeamId))
                        |> Option.bind (fun beam -> Array.tryHead beam.Applicators)
                        |> Option.map (fun app -> app.Id)
                        |> Option.defaultValue ""

        let region =
            if draft.Acquisition.ReferenceSource.StartsWith("Dedicated unirradiated TIFF") then
                draft.Acquisition.ReferenceRegion
            else
                m.BlankRegion

        {
            m with
                Draft = Some draft
                Selections = selections
                ActiveApplicator = active
                ReferenceMode = false
                File = None
                Busy = false
                Review = None
                Saved = false
                BlankRegion = region
                ManualCenters = sameDraft && m.ManualCenters
                Errors =
                    let existing =
                        if sameDraft then
                            m.Errors |> Map.remove ReferenceRoi |> Map.remove ReferenceFile
                        else
                            Map.empty

                    match Array.tryHead draft.Warnings with
                    | Some warning -> Map.add ReferenceFile warning existing
                    | None -> existing
        }
        |> autoReview
    | SelectApplicator id ->
        {
            m with
                ActiveApplicator = id
                ReferenceMode = false
                Errors = Map.remove CenterFit m.Errors
        },
        Cmd.none
    | ReferenceMode enabled ->
        {
            m with
                ReferenceMode = enabled
                Errors = Map.remove ReferenceRoi (Map.remove CenterFit m.Errors)
        },
        Cmd.none
    | SetReference _ when m.Busy -> m, Cmd.none
    | SetReference(dedicated, x, y) ->
        match m.Draft with
        | Some d ->
            {
                working ReferenceRoi m with
                    ReferenceErrorDedicated = dedicated
            },
            call
                api.setReference
                {
                    DraftId = d.Id
                    X = x
                    Y = y
                    Dedicated = dedicated
                }
                Imported
        | None -> failure m "No pending scan."
    | UploadReference(file, name) ->
        match m.Draft with
        | None -> failure m "No pending scan."
        | Some draft ->
            let upload () = async {
                let! bytes = readFile file |> Async.AwaitPromise

                return!
                    api.uploadReference {
                        DraftId = draft.Id
                        FileName = name
                        Base64 = bytes
                    }
            }

            working ReferenceFile m, call upload () (fun outcome -> ReferenceUploaded((file, name), outcome))
    | ReferenceUploaded(_, Error e) -> failure m e
    | ReferenceUploaded(file, Ok draft) ->
        {
            m with
                BlankFile = Some file
                BlankRegion = None
                Busy = false
        },
        Cmd.ofMsg (Imported(Ok draft))
    | RefineCenter _ when m.Busy -> m, Cmd.none
    | RefineCenter(id, x, y) ->
        match m.Draft with
        | None -> failureAt CenterFit m "Open a measurement TIFF."
        | Some draft ->
            let revised = {
                working CenterFit m with
                    Selections =
                        if HistoricalNaming.tryMeasurement draft.FileName |> Option.isSome then
                            [||]
                        else
                            m.Selections |> Array.filter (fun s -> s.ApplicatorId <> id)
                    Review = None
                    Saved = false
                    ManualCenters = true
                    Errors = m.Errors |> Map.remove CenterFit |> Map.remove Profiles
            }

            revised,
            call
                api.refineCenter
                {
                    DraftId = draft.Id
                    ApplicatorId = id
                    X = x
                    Y = y
                }
                (fun result -> CenterRefined(id, result))
    | CenterRefined(_, Error e) -> failureAt CenterFit m e
    | CenterRefined(id, Ok candidate) ->
        let single =
            m.Draft
            |> Option.exists (fun d -> HistoricalNaming.tryMeasurement d.FileName |> Option.isSome)

        let selections =
            Array.append
                (m.Selections
                 |> Array.filter (fun f ->
                     not single
                     && f.ApplicatorId <> id
                     && (abs (f.X - candidate.X) > 2.0 || abs (f.Y - candidate.Y) > 2.0)))
                [|
                    {
                        ApplicatorId = id
                        X = candidate.X
                        Y = candidate.Y
                    }
                |]

        {
            m with
                Selections = selections
                ActiveApplicator = id
                Busy = false
                ManualCenters = true
                Review = None
                ReferenceMode = false
                Errors = Map.remove CenterFit m.Errors
        }
        |> autoReview
    | Remove id ->
        {
            m with
                Selections = m.Selections |> Array.filter (fun f -> f.ApplicatorId <> id)
                ManualCenters = true
                Review = None
                Errors = Map.remove CenterFit m.Errors
        }
        |> autoReview
    | ReviewFields when m.Busy -> m, Cmd.none
    | ReviewFields ->
        match m.Draft with
        | Some draft ->
            working Profiles m,
            call
                api.review
                {
                    DraftId = draft.Id
                    Selections = m.Selections
                }
                Reviewed
        | None -> failure m "No pending scan."
    | Reviewed(Error e) -> failure m e
    | Reviewed(Ok detail) ->
        {
            m with
                Review = Some detail
                ActiveField = detail.Fields[0].Field.Id
                Saved = false
                Busy = false

        },
        Cmd.none
    | Save ->
        match m.Draft, m.Review with
        | Some draft, Some _ ->
            working SaveMeasurement m,
            call
                api.save
                {
                    DraftId = draft.Id
                    Selections = m.Selections
                }
                SavedScan
        | _ -> failureAt SaveMeasurement m "Calculate the selected fields before saving."
    | SavedScan(Error e) -> failure m e
    | SavedScan(Ok detail) ->
        {
            m with
                Review = Some detail
                Draft = None
                Saved = true
                Page = History
                ActiveField = detail.Fields[0].Field.Id
                Errors = Map.empty
        }
        |> nextFile
    | Discard ->
        match m.Draft with
        | Some d -> working DiscardMeasurement m, call api.discard d.Id Discarded
        | None -> { m with Review = None }, Cmd.none
    | Discarded(Error e) -> failure m e
    | Discarded(Ok()) ->
        {
            m with
                Busy = false
                Draft = None
                Review = None
                Selections = [||]
                Saved = false
                Errors = Map.empty
                ManualCenters = false
        }
        |> nextFile
    | HistoryFilter(machine, beam, app) ->
        {
            m with
                HistoryMachine = machine
                HistoryBeam = beam
                HistoryApplicator = app
        },
        Cmd.none
    | OpenScan(scan, field) ->
        {
            working (HistoryOpen field) m with
                ActiveField = field
                Page = History
                Review = None
                Saved = false
        },
        call api.getScan scan ScanOpened
    | ScanOpened(Error e) -> failure m e
    | ScanOpened(Ok detail) ->
        {
            m with
                Review = Some detail
                Busy = false
                Saved = true
        },
        Cmd.none
    | FieldSelected id ->
        {
            m with
                ActiveField = id
                Approver = ""
                Errors = Map.remove BaselineApprover m.Errors
        },
        Cmd.none
    | ApproverChanged name ->
        {
            m with
                Approver = name
                Errors = Map.remove BaselineApprover m.Errors
        },
        Cmd.none
    | ApproveBaseline ->
        if String.IsNullOrWhiteSpace m.Approver then
            failureAt BaselineApprover m "Enter the approver name."
        elif m.Saved then
            working BaselineApprover m,
            call
                api.approveBaseline
                {
                    FieldId = m.ActiveField
                    ApprovedBy = m.Approver
                }
                BaselineApproved
        else
            failureAt BaselineApprover m "Save the measurement first."
    | BaselineApproved(Error e)
    | HistoryChanged(Error e) -> failure m e
    | BaselineApproved(Ok workspace)
    | HistoryChanged(Ok workspace) -> refreshHistory workspace m, Cmd.none
    | ClearBaseline id -> working (BaselineClear id) m, call api.clearBaseline id HistoryChanged
    | DeleteField id -> working (HistoryDelete id) m, call api.deleteField id HistoryChanged

/// Finds a registered machine by identifier.
let findMachine m id =
    m.Workspace.Machines |> Array.tryFind (fun x -> x.Id = id)

/// Finds all beams registered for the selected machine.
let beams m id =
    findMachine m id |> Option.map (fun a -> a.Beams) |> Option.defaultValue [||]

/// Finds the commissioned applicators for an energy/filter combination.
let applicators m machine beam =
    beams m machine
    |> Array.tryFind (fun x -> x.Id = beam)
    |> Option.map (fun a -> a.Applicators)
    |> Option.defaultValue [||]