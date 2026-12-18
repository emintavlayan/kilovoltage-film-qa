module MethodsView

open System
open Shared
open Feliz
open ClientState
open ViewComponents

/// Presents the scientific provenance and limits of the application.
let methodsView () =
    Html.section [
        prop.className "panel"
        prop.children [
            Html.h2 "Methods and limitations"
            Html.p
                "Research / local QA tool. Not commissioned for clinical decisions. Results require independent review."
            Html.a [
                prop.href "https://pmc.ncbi.nlm.nih.gov/articles/PMC13722799/"
                prop.target "_blank"
                prop.text "AAPM MPPG 18.a — full guideline"
            ]
            Html.p [
                prop.children [
                    Html.a [
                        prop.href "https://pmc.ncbi.nlm.nih.gov/articles/PMC13722799/pdf/"
                        prop.target "_blank"
                        prop.text "Guideline PDF"
                    ]
                    Html.text " · section 5 and Table 3"
                ]
            ]
            Html.h3 "Guideline-related"
            Html.ul [
                Html.li
                    "Commissioning: uniformity in both principal axes within 10% across the central 80% of the applicator at depth ≤5 mm."
                Html.li
                    "Annual: profile constancy within ±5% of commissioning baseline for the lowest energy/filter and largest clinically used applicator; more combinations can be measured locally."
                Html.li
                    "Annual field-size congruence at nominal FSD/SSD: ±2 mm for all clinical beam and applicator combinations."
            ]
            Html.h3 "Local computational definitions (not prescribed equations)"
            Html.ul [
                Html.li
                    "TIFF (current protocol: 48-bit RGB / 300 DPI); 16-bit red channel for analysis, original TIFF and metadata retained. Historical 8/16-bit RGB(A) and grayscale are supported as labeled screening only. 8-bit values are converted to the 16-bit scale by multiplying by 257. Physical scale comes from TIFF resolution tags or a documented manual DPI override. The displayed preview is downsampled only."
                Html.li
                    "netOD = log10(unexposed red / measured red). Optional approved piecewise-linear dose conversion; no upper extrapolation. Negative netOD is clipped to zero."
                Html.li
                    "Profiles: 0.1 mm fixed grid, 1 mm perpendicular averaging strip, normalized to each principal-axis center."
                Html.li
                    "Uniformity = max absolute deviation from 100% inside ±40% of nominal diameter. Field size = distance between interpolated 50% crossings."
                Html.li
                    "Constancy = max absolute normalized-profile difference (percentage points) within central 80%; local interpretation of ±5%. Compare only compatible acquisition conditions and algorithm versions."
                Html.li
                    "Supplementary: flatness = 100(max−min)/(max+min); symmetry = maximum opposed-point difference in percentage points; penumbra = interpolated 20–80% distance."
                Html.li
                    "Field detection proposes seed locations and refines a free-radius circle from outward red-channel contrast edges using robust angular consensus. An approximate click starts another local fit. The image displays the nominal diameter, central 80% and profile axes; measured 50% diameters remain numerical results."
            ]
        ]
    ]