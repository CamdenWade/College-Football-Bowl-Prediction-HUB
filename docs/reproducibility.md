# Reproducibility and application QA

## Source-review scope
The four included source files are byte-identical to the previously accepted application implementation. This checkout does not contain the data snapshot and therefore cannot reproduce the running dashboard by itself.
The original private/deployed viewer uses a pinned initial snapshot whose manifest and all table payloads are validated before decoding. No alternative snapshot or live API fallback is proposed here.
If you already possess the exact independently authorized snapshot, the original application entry point is shiny::runApp('shiny_app') after installing the required packages and restoring the accepted private snapshot under its expected directory. This is not an instruction to retrieve provider data or bypass the loader.
The full training pipeline and model binaries are outside the repository scope. For a demonstration, use the deployed viewer linked in the README.

## Direct runtime reference
The accepted local R reference was 4.5.2. Package license descriptions below are recorded local package metadata, not a legal review of every transitive dependency. No package code is bundled.
| Package | Accepted local version | DESCRIPTION license |
| --- | --- | --- |
| shiny | 1.16.1 | MIT + file LICENSE |
| bslib | 0.12.0 | MIT + file LICENSE |
| htmltools | 0.5.9 | GPL (>= 2) |
| DT | 0.34.0 | MIT + file LICENSE |
| plotly | 4.12.1 | MIT + file LICENSE |
| digest | 0.6.39 | GPL (>= 2) |

Accepted initial snapshot manifest SHA-256: `5ff130bee178eedd203e8780d182f7e9f77a4163bb1527660c2de75df9c57335`
Original forecast release SHA-256: `1364da08597310fe2a0a1b2c52ed4a8167a51c8fa26d4456474607e18ab27984`

## QA limitations
Prior local QA covered 35 renderers and filter/interaction matrices; a separate local R process ran the accepted standalone bundle. Public availability was checked and the public stylesheet matched the accepted source bytes.
The operator attested 14 selected live interaction groups across eight tabs and a narrow desktop viewport. One automated remote renderer check timed out; the cause is unresolved and the failed test was not reclassified.
No comprehensive automated remote interaction, physical mobile-device, remote OS/package or remote full-bundle verification is claimed.
