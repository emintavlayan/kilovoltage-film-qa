namespace Shared

open System

[<Measure>]
type mm

/// Identifies a circular applicator commissioned for a beam.
type Applicator = {
    Id: string
    Name: string
    DiameterMm: float
}

/// Represents one commissioned energy and filter combination.
type Beam = {
    Id: string
    Kvp: int
    Filter: string
    Applicators: Applicator array
}

/// Represents a kilovoltage therapy machine, not a linac imager.
type Machine = {
    Id: string
    Name: string
    Beams: Beam array
    Verified: bool
}

/// Represents the measured and approved piecewise-linear dose calibration.
type CalibrationPoint = { NetOd: float; DoseGy: float }

/// Records all scan-specific acquisition and analysis metadata.
type Acquisition = {
    MachineId: string
    BeamId: string
    MeasurementDate: string
    Operator: string
    DepthMm: float
    AtNominalFsd: bool
    ProtocolId: string
    UnexposedRed: float
    ReferenceRegion: (float * float) option
    ReferenceSd: float option
    ReferenceSource: string
    DpiOverride: float option
    Calibration: CalibrationPoint array
    CalibrationId: string
    DetectionNetOd: float
    AnodeCathodeAxis: string
    Notes: string
}

/// Represents a detected field in original image pixel coordinates.
type Candidate = {
    X: float
    Y: float
    DiameterMm: float
    Circularity: float
    FitResidualMm: float
}

/// Represents a reviewed center and its assigned applicator.
type FieldSelection = {
    ApplicatorId: string
    X: float
    Y: float
}

/// Describes the actual source TIFF, independently of its normalized analysis representation.
type FilmFormat = {
    BitsPerChannel: int
    ChannelCount: int
    ReportedDpiX: float option
    ReportedDpiY: float option
    EffectiveDpiX: float
    EffectiveDpiY: float
    ScaleSource: string
    LegacyReasons: string array
}

/// Represents a dedicated unirradiated TIFF retained with the measurement scan.
type ReferenceFilm = {
    FileName: string
    Preview: string
    Width: int
    Height: int
    Format: FilmFormat
}

/// Represents a scan awaiting review.
type Draft = {
    Id: string
    FileName: string
    Width: int
    Height: int
    MmPerPixelX: float
    MmPerPixelY: float
    Preview: string
    Format: FilmFormat
    ReferenceFilm: ReferenceFilm option
    Acquisition: Acquisition
    Candidates: Candidate array
    Selections: FieldSelection array
    Warnings: string array
}

/// Represents a sampled central-axis-normalized profile point.
type ProfilePoint = { PositionMm: float; Percent: float }

/// Represents the metrics of one principal axis.
type AxisMetrics = {
    Profile: ProfilePoint array
    HomogeneityPercent: float
    DiameterMm: float
    FlatnessPercent: float
    SymmetryPercent: float
    LeftPenumbraMm: float
    RightPenumbraMm: float
}

/// Represents physics results for one irradiation.
type FieldResult = {
    Id: string
    ScanId: string
    Applicator: Applicator
    CenterX: float
    CenterY: float
    CenterResponse: float
    LR: AxisMetrics
    TG: AxisMetrics
    DoseCalibrated: bool
    AlgorithmVersion: string
    Acquisition: Acquisition
    MachineName: string
    BeamLabel: string
    BeamKvp: int
    FileName: string
    ImportedUtc: string
    MppgAnnualProfile: bool
    VerifiedMachine: bool
    Format: FilmFormat
}

/// Represents a current baseline designation.
type Baseline = {
    FieldId: string
    ApprovedBy: string
    ApprovedUtc: string
}

/// Represents the effective baseline comparison.
type BaselineComparison = {
    ReferenceId: string
    ReferenceDate: string
    ReferenceLegacy: bool
    LRMaxDifference: float
    TGMaxDifference: float
    ReferenceLR: ProfilePoint array
    ReferenceTG: ProfilePoint array
}

/// Represents a historic result with its effective baseline.
type Evaluation = {
    Field: FieldResult
    Baseline: Baseline option
    Comparison: BaselineComparison option
    ComparisonNote: string
}

/// Represents the approved scan preview and acquisition metadata.
type ScanDetail = {
    Draft: Draft
    Fields: Evaluation array
}

/// Represents an import request with the untouched TIFF encoded for transport.
type ImportRequest = {
    FileName: string
    Base64: string
    Acquisition: Acquisition
}

/// Identifies a reviewed unexposed film region in original pixels.
type ReferenceRequest = {
    DraftId: string
    X: float
    Y: float
    Dedicated: bool
}

/// Represents an optional dedicated unirradiated reference upload.
type ReferenceUpload = {
    DraftId: string
    FileName: string
    Base64: string
}

/// Represents an approximate click to start a local automatic circle fit.
type RefineRequest = {
    DraftId: string
    ApplicatorId: string
    X: float
    Y: float
}

/// Represents reviewed selections before committing a scan.
type ReviewRequest = {
    DraftId: string
    Selections: FieldSelection array
}

/// Represents a baseline designation.
type BaselineRequest = { FieldId: string; ApprovedBy: string }

/// Represents a local machine registration request.
type MachineRequest = {
    Name: string
    Kvp: int
    Filter: string
    DiametersMm: float array
}

/// Represents the initial configuration and historical data.
type Workspace = {
    Machines: Machine array
    History: Evaluation array
}

/// Defines the strongly typed SAFE API.
type IQaApi = {
    load: unit -> Async<Result<Workspace, string>>
    registerMachine: MachineRequest -> Async<Result<Machine, string>>
    addBeam: string * MachineRequest -> Async<Result<Machine, string>>
    importFilm: ImportRequest -> Async<Result<Draft, string>>
    uploadReference: ReferenceUpload -> Async<Result<Draft, string>>
    setReference: ReferenceRequest -> Async<Result<Draft, string>>
    refineCenter: RefineRequest -> Async<Result<Candidate, string>>
    review: ReviewRequest -> Async<Result<ScanDetail, string>>
    save: ReviewRequest -> Async<Result<ScanDetail, string>>
    discard: string -> Async<Result<unit, string>>
    getScan: string -> Async<Result<ScanDetail, string>>
    approveBaseline: BaselineRequest -> Async<Result<Workspace, string>>
    clearBaseline: string -> Async<Result<Workspace, string>>
    deleteField: string -> Async<Result<Workspace, string>>
}