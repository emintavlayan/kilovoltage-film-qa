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

type Model = {
    Page: Page
    Workspace: Workspace
    Busy: bool
    Error: string
    Notice: string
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
    | Assign of FieldSelection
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
        Error = ""
        Notice = ""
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
        Review = None
        Saved = false

        HistoryMachine = ""
        HistoryBeam = ""
        HistoryApplicator = ""
        ActiveField = ""
        Approver = ""
    },
    call api.load () Loaded

/// Starts an operation and clears obsolete feedback.
let working m = {
    m with
        Busy = true
        Error = ""
        Notice = ""
}

/// Records an operation failure without discarding reviewed inputs.
let failure m e =
    { m with Busy = false; Error = e }, Cmd.none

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
                Error = ""
                Notice = ""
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
                    Error = ""
                    Notice = ""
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
    | Loaded(Error e) -> failure m e
    | FormChanged form -> { m with Form = form }, Cmd.none
    | CatalogChanged catalog -> { m with Catalog = catalog }, Cmd.none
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
                working m, call api.registerMachine request Registered
            else
                working m, call api.addBeam (c.MachineId, request) Registered
        | _ -> failure m "Enter a whole-number kVp and comma-separated diameters."
    | Registered(Error e) -> failure m e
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
                Notice = "Configuration registered."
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
        | None -> failure m "Select at least one measurement TIFF."
        | Some _ when blanks.Length > 1 -> failure m "Select only one unirradiated TIFF for the import."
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
                    Error = ""
                    Notice = ""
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
                Error = ""
                Notice = ""
        },
        call api.load () Loaded
    | Upload ->
        match m.File, acquisition m.Form with
        | None, _ -> failure m "Select a TIFF file."
        | _, Error e -> failure m e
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
            | _, Error e -> failure m e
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

                working m, call upload () Imported
    | Imported(Error e) -> failure m e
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
                Error = ""
                Notice = ""
        }
        |> autoReview
    | SelectApplicator id ->
        {
            m with
                ActiveApplicator = id
                ReferenceMode = false
        },
        Cmd.none
    | ReferenceMode enabled ->
        {
            m with
                ReferenceMode = enabled

        },
        Cmd.none
    | SetReference _ when m.Busy -> m, Cmd.none
    | SetReference(dedicated, x, y) ->
        match m.Draft with
        | Some d ->
            working m,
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

            working m, call upload () (fun outcome -> ReferenceUploaded((file, name), outcome))
    | ReferenceUploaded(_, Error e) -> failure m e
    | ReferenceUploaded(file, Ok draft) ->
        {
            m with
                BlankFile = Some file
                BlankRegion = None
                Busy = false
        },
        Cmd.ofMsg (Imported(Ok draft))
    | Assign _ when m.Busy -> m, Cmd.none
    | Assign selection ->
        let single =
            m.Draft
            |> Option.exists (fun d -> HistoricalNaming.tryMeasurement d.FileName |> Option.isSome)

        let selections =
            Array.append
                (m.Selections
                 |> Array.filter (fun f ->
                     not single
                     && f.ApplicatorId <> selection.ApplicatorId
                     && (abs (f.X - selection.X) > 2.0 || abs (f.Y - selection.Y) > 2.0)))
                [| selection |]

        {
            m with
                Selections = selections
                ManualCenters = true
                Review = None
                ActiveApplicator = selection.ApplicatorId
                Error = ""
                ReferenceMode = false
        }
        |> autoReview
    | Remove id ->
        {
            m with
                Selections = m.Selections |> Array.filter (fun f -> f.ApplicatorId <> id)
                ManualCenters = true
                Review = None
                Error = ""
        },
        Cmd.none
    | ReviewFields when m.Busy -> m, Cmd.none
    | ReviewFields ->
        match m.Draft with
        | Some draft ->
            working m,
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
            working m,
            call
                api.save
                {
                    DraftId = draft.Id
                    Selections = m.Selections
                }
                SavedScan
        | _ -> failure m "Review and explicitly approve the assigned centers first."
    | SavedScan(Error e) -> failure m e
    | SavedScan(Ok detail) ->
        {
            m with
                Review = Some detail
                Draft = None
                Saved = true
                Page = History
                ActiveField = detail.Fields[0].Field.Id
                Notice = "Measurement saved."
        }
        |> nextFile
    | Discard ->
        match m.Draft with
        | Some d -> working m, call api.discard d.Id Discarded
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
                Notice = ""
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
            working m with
                ActiveField = field
                Page = History
                Saved = true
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
    | FieldSelected id -> { m with ActiveField = id }, Cmd.none
    | ApproverChanged name -> { m with Approver = name }, Cmd.none
    | ApproveBaseline ->
        if m.Saved then
            working m,
            call
                api.approveBaseline
                {
                    FieldId = m.ActiveField
                    ApprovedBy = m.Approver
                }
                BaselineApproved
        else
            failure m "Save measurement before approving a baseline."
    | BaselineApproved(Error e) -> failure m e
    | BaselineApproved(Ok workspace) ->
        let review =
            m.Review
            |> Option.map (fun r -> {
                r with
                    Fields = workspace.History |> Array.filter (fun e -> e.Field.ScanId = r.Draft.Id)
            })

        {
            m with
                Workspace = workspace
                Review = review
                Busy = false
                Notice = "Baseline approved, effective from its measurement date."
                Approver = ""
        },
        Cmd.none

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