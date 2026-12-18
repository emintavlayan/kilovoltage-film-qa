# Film analysis methods

## Guideline and local procedure

Primary reference: [AAPM MPPG 18.a (2026), Superficial radiation therapy using low-energy kilovoltage x-rays](https://pmc.ncbi.nlm.nih.gov/articles/PMC13722799/) — [PDF](https://pmc.ncbi.nlm.nih.gov/articles/PMC13722799/pdf/), §5 and Table 3. DOI [10.1002/acm2.70857](https://doi.org/10.1002/acm2.70857).

- Commissioning uniformity: at depths up to 5 mm, examine the central 80% of applicator dimensions along the anode–cathode and perpendicular axes; the stated uniformity criterion is 10%.
- Annual profile constancy: compare the lowest-energy/filter and largest clinically used applicator with the commissioning reference (±5%). Equal lowest-kVp combinations are all flagged conservatively because kVp alone does not rank filters. Additional profiles are a local extension.
- Annual field/applicator congruence: ±2 mm at specified FSD/SSD across commissioned combinations.

The software implements only the circular-field film analysis portion of the guideline; it is not a complete MPPG QA checklist. The following metric definitions are **local implementations**, not equations quoted from MPPG 18.a.

## Acquisition and conversion

Read unsigned contiguous 8/16-bit RGB(A) or grayscale. The standard protocol is RGB16 at 300 DPI; an older scan may be imported and explicitly labeled non-standard. Retain all original bytes; analyze red (grayscale intensity for historical grayscale) and create an 8-bit preview unrelated to calculations. Source DPI in inch or centimetre units sets independent X/Y spacing. An explicit known-DPI override is isotropic and legacy-labeled. 8-bit pixel values are expanded by 257; there is no recovery of lost precision. Bright/dark saturation at sampled points is an analysis error.

Use a measured unirradiated-film red-channel mean I0 from the same film lot and scan conditions. Select a 2 mm square ROI in a dedicated blank TIFF or an unexposed area of the measurement TIFF. A local ROI uniformity check requires SD/mean ≤2%; that does not prove the ROI is unirradiated. All irradiations in one import share the same reference. A manually supplied value is recorded as such; for 8-bit input use the 16-bit-equivalent intensity.

Net optical density: log10(I0/I). Negative values are clipped to zero; upper calibration extrapolation is not allowed. The optional local calibration is a strictly monotone piecewise-linear table anchored at (0,0), independently commissioned for the same beam, film lot, scanning protocol and dose range. Uncalibrated values are normalized netOD, **not normalized dose**. Never reuse a dose curve just because the scan has a similar appearance.

## Geometry and profiles

Coarse segmentation uses a configurable netOD threshold to propose seed locations. Local refinement searches outward red-channel contrast edges along 64 radial rays in physical coordinates. Deterministic three-ray consensus and least-squares fitting estimate a free-radius circle; angular support, fit residual, displacement and proximity to the nominal applicator scale constrain acceptance. A reviewer can initiate another fit with an approximate interior click. A failed fit leaves the field unassigned. Geometry does not depend on the measured unirradiated reference and is not a separate radiation-field diameter measurement. Review the fitted center, orientation and non-overlap.

LR is increasing image X and TG increasing image Y. Confirm which is anode–cathode (or mark unknown). The profiles extend to ±72% of nominal diameter using a fixed 0.1 mm grid and 1 mm-wide perpendicular averaging strip. Bilinear red-channel interpolation precedes netOD and calibration. Each profile is normalized to its own central sample; center response is the mean of the two axes. Independent physical coordinate scales are used. The solid green nominal circle, dashed green central 80% circle and cyan profile axes are displayed. Measured 50% profile diameters remain numerical results; coarse segmentation and fitted contrast edges are not displayed as dose contours.

Primary checks:
- Uniformity H = max |P(x) − 100| over the central 80% of the nominal applicator diameter. Criterion ≤10%.
- Field diameter = distance between first outward, linearly interpolated 50% crossings of P. Compare each axis with nominal diameter. Criterion absolute difference ≤2 mm. Grade only at nominal surface FSD/SSD (0 mm depth), with standard source and dose calibration.
- Baseline constancy = max |P_current(x) − P_reference(x)| in percentage points over the central 80%. Local interpretation of the guideline constancy limit, not a quoted MPPG formula. Both profiles must use the same physical sample grid, measurement protocol, machine/beam/applicator, depth/FSD, orientation, calibration identity and points, and algorithm version. Legacy or uncalibrated measurements and legacy references are screening-only.

Supplementary:
- Flatness = 100(max−min)/(max+min) in the central region.
- Symmetry = maximum absolute opposed-point difference in normalized percentage points within the central region.
- Negative/positive penumbra = distance between 20% and 80% crossings on each side.

No threshold is assigned to supplementary metrics. Missing or recrossed thresholds, out-of-range samples, overlapping reviewed nominal fields and unavailable image margins invalidate analysis. For a 0.1 mm interpolated grid the actual independent resolution still depends on the scan DPI.

## Validation before clinical use

- Verify physical orientation, effective DPI and scale independently using known dimensions. Test 8/16-bit source, scanners, compression and metadata; test real artifacts, film masks and nonuniform exposure.
- Validate dose calibration, lot, post-irradiation scan timing, scanner lateral response, repeatability, unexposed reference and background. There is no automatic lateral scanner correction or multichannel calibration.
- Compare H, field boundaries, profile constancy, and supplemental values with independently established reference tool/data for all commissioned combinations. Establish local repeatability, uncertainty, numerical tolerance and acceptance policy.
- Confirm the interpretation of ±5% and the 50% boundary as locally accepted. Confirm the machine catalog, depth and FSD conventions. Independently review baseline changes.
- Test data integrity, access control, backups, audit procedures, clinical network security and institutional release. A manually typed operator or baseline approver is not authenticated. Baseline designations can be cleared, and erroneous saved measurements can be deleted in History. Comparisons are resolved against the remaining date-effective references. These operations are not yet authenticated or recorded in a separate audit trail; document corrections under the local QA procedure.
