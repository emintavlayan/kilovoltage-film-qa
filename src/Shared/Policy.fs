namespace Shared

module Policy =
    let algorithmVersion = "1.0.0"

    /// Identifies the central profile region as a fraction of nominal diameter.
    let centralFraction = 0.8
    /// Defines the local implementation of the commissioning uniformity criterion.
    let homogeneityLimitPercent = 10.0
    /// Defines the congruence limit in millimetres.
    let fieldSizeLimitMm = 2.0
    /// Defines the local pointwise profile constancy criterion in percentage points.
    let constancyLimitPercentagePoints = 5.0

    /// Determines whether the profile is the minimum annual MPPG combination.
    let isAnnualProfile (machine: Machine) (beam: Beam) (applicator: Applicator) =
        let lowest = machine.Beams |> Array.minBy (fun b -> b.Kvp)
        let largest = beam.Applicators |> Array.maxBy (fun a -> a.DiameterMm)
        beam.Kvp = lowest.Kvp && applicator.DiameterMm = largest.DiameterMm

    /// Checks calibration and clinical geometry prerequisites before grading uniformity.
    let canGradeUniformity (field: FieldResult) =
        field.Format.LegacyReasons.Length = 0
        && field.VerifiedMachine
        && field.BeamKvp >= 50
        && field.BeamKvp <= 100
        && field.DoseCalibrated
        && field.Acquisition.DepthMm <= 5.0

    /// Checks clinical geometry before grading field congruence.
    let canGradeFieldSize (field: FieldResult) =
        field.Format.LegacyReasons.Length = 0
        && field.VerifiedMachine
        && field.BeamKvp >= 50
        && field.BeamKvp <= 100
        && field.DoseCalibrated
        && field.Acquisition.AtNominalFsd
        && field.Acquisition.DepthMm = 0.0