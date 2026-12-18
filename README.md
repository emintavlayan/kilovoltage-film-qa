# Kilovoltage Therapy Film QA

F# SAFE application for radiochromic-film QA of kilovoltage **therapy** units. Not a tool for linac kV imaging. This is an engineering implementation for local commissioning and retrospective review; it is **not validated or released for clinical decisions**.

## Start

Requires .NET SDK 8, Node.js 18/20/22/24 and npm 9–11. The repository retains SAFE 5.1.2, Saturn, Fable, Elmish and Feliz. All .NET packages are managed by explicit project references rather than Paket.

```sh
dotnet tool restore
dotnet restore Application.sln
dotnet run
```

Navigate to <http://localhost:8080>. The API listens only on 127.0.0.1:5000 by default.

```sh
dotnet test Application.sln
dotnet run -- Bundle
cd deploy
dotnet Server.dll
```

The packaged application is available at <http://127.0.0.1:5000>. To deploy locally on Ubuntu, use the .NET 8 ASP.NET Core runtime and the packaged deploy directory. Set `KVQA_DATA_DIR` to an access-controlled writable directory outside the application bundle. If needed, set `KVQA_LISTEN_URL` explicitly (and `SERVER_PROXY_PORT` when using Vite). **Do not expose the unprotected API to the clinical network or internet.** Authentication, role-based access, TLS and institutional approval are required before shared deployment. Operator names and approval names are manually entered provenance, not authenticated signatures.

## Workflow

1. **Machines** — register the actual therapy machine and each commissioned energy/filter combination and its circular applicators, including 20, 30, 40 and 60 mm where appropriate. No assumed machine name, energy or filtration has been preloaded.
2. **Import** — select the machine and beam, date (defaults to today, editable for historical scans), depth, nominal FSD/SSD condition, operator, protocol ID, orientation and calibration. Upload one TIFF with one or several irradiated circular fields.
3. **Common reference** — provide a measured 16-bit-equivalent unexposed intensity, or select a 2 mm unexposed-film ROI in the measurement TIFF. Alternatively upload a dedicated unirradiated TIFF in the review screen and click a homogeneous region. It must come from the same film lot/scanner conditions with compatible channel depth, channels and DPI. The common mean is used for every field. The source, ROI coordinates, standard deviation (when sampled), optional reference TIFF and original measurement TIFF are retained. The app cannot determine whether a selected patch actually represents unexposed film.
4. **Review** — automatic connected-component detection and circle fitting propose centers matched to nominal applicator diameters. Change assignments, click the film or adjust pixel coordinates. Preview both profiles and metrics. Partial scans are allowed and omitted fields are explicitly identified; they do not count as measured.
5. **Approve and save** — confirm the metadata, assignments and calculated profiles. The original, review settings and immutable field measurements are committed together.
6. **History** — filter by machine/beam/applicator, inspect saved scans and profiles, export numerical results and curves. Designate an independently reviewed reference measurement as a baseline effective from its measurement date. Later compatible measurements compare against the latest baseline on or before their dates. Earlier ones never compare to a future baseline.

### Current and legacy TIFF

Preferred acquisition: single-page, lossless 48-bit RGB (16 bits/channel) TIFF at nominal 300 DPI. Accepted legacy source formats: unsigned 8/16-bit contiguous RGB(A) and grayscale, with supported strips, top-left orientation and TIFF physical resolution metadata. Use the actual known DPI override if TIFF metadata is missing or incorrect. A manual override is isotropic; anisotropic scale is preserved when read from TIFF metadata. Unsupported format, saturation, cropped profiles or invalid scale are reported as errors rather than silently substituted. Legacy bit depth, channel count, non-300 DPI and manual overrides are visible in review/history/export and are screening-only. 8-bit intensities are expanded exactly by multiplying by 257, not treated as actual 16-bit precision. A newer measurement compared against a legacy reference also remains screening for constancy.

The data directory contains `qa.sqlite`, including original TIFF BLOBs and metadata; use SQLite online backup or stop the app before copying the database and associated WAL state. Do not edit the database manually. Pending drafts can be discarded in the app; abandoned drafts persist (no automatic deletion). There is deliberately no deletion of approved records from the UI.

## Scientific conventions

See [Methods and clinical validation](docs/methods.md). Local computational definitions are distinguished from guideline statements. No patient information is needed; do not upload patient identifiers.

## Implementation and tests

- `src/Shared`: machine catalog, acquisition, measurement, baseline and typed API contracts.
- `src/Server`: TIFF decoding, detection, profile analysis, SQLite repository and Result-based workflows.
- `src/Client`: Elmish state and Feliz views; no external image or graph service.
- `tests`: xUnit tests of policy, parsing, synthetic circles, compressed TIFF, legacy scanning, unexposed reference and chronological baseline selection.

The application has no automated clinical approval mechanism. Validate scanner/film response, optical density conversion, geometry, analysis definitions, tolerances and local measurement procedure using independent commissioning measurements before using results clinically.
