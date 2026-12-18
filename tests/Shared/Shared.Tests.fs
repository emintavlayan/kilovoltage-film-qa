module Shared.Tests

open Xunit
open Shared

/// Checks that annual profile scope selects the lowest registered kVp and largest applicator.
[<Fact>]
let ``Annual profile scope is distinct from field size scope`` () =
    let small: Applicator = {
        Id = "small"
        Name = "20"
        DiameterMm = 20.0
    }

    let large: Applicator = {
        Id = "large"
        Name = "60"
        DiameterMm = 60.0
    }

    let low: Beam = {
        Id = "low"
        Kvp = 50
        Filter = "F1"
        Applicators = [| small; large |]
    }

    let high: Beam = {
        Id = "high"
        Kvp = 100
        Filter = "F2"
        Applicators = [| small; large |]
    }

    let machine: Machine = {
        Id = "machine"
        Name = "Unit"
        Beams = [| low; high |]
        Verified = true
    }

    Assert.True(Policy.isAnnualProfile machine low large)
    Assert.False(Policy.isAnnualProfile machine low small)
    Assert.False(Policy.isAnnualProfile machine high large)

/// Checks the documented policy constants.
[<Fact>]
let ``Guideline related limits are explicit`` () =
    Assert.Equal(0.8, Policy.centralFraction)
    Assert.Equal(10.0, Policy.homogeneityLimitPercent)
    Assert.Equal(2.0, Policy.fieldSizeLimitMm)
    Assert.Equal(5.0, Policy.constancyLimitPercentagePoints)