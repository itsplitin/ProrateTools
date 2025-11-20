# ProrateTools

AutoLISP tools for land surveying proration calculations in AutoCAD/Carlson/Civil 3D.

## Overview

ProrateTools provides boundary establishment utilities focused on proration calculations for lines and curves, avoiding Compass Rule adjustments on property boundaries.

## Commands

### PRORATE
Master command with two modes:
- **Lines** → PRORATEL
- **Curves** → PRORATEC

### PRORATEL (Line Proration)
- Enter RECORD total distance
- Get MEASURED total by:
  - **Type**: Enter distance manually
  - **Pick**: Select two COGO points/endpoints
  - **Select**: Select a LINE entity
- Enter record segment distances until DONE
- Optional: Draw prorated segments on "PRORATED" layer

### PRORATEC (Curve Proration)
- Get RECORD total delta by:
  - **Type**: Enter D M S format
  - **Add**: Sum multiple record segments
- Get MEASURED total delta by:
  - **Type**: Enter D M S format
  - **Select**: Select ARC entity
- Enter record segment deltas (D M S) until DONE
- Optional radius for arc length calculations
- Optional: Draw prorated curve segments on "PRORATED" layer

## Features

- COGO-friendly point picking
- DMS (Degrees Minutes Seconds) input/output for curves
- Automatic proration ratio calculation
- Optional drawing of prorated geometry
- Proper error handling and validation

## Installation

Load `ProrateTools_v6.lsp` in AutoCAD using APPLOAD or add to startup suite.

## Boundary Philosophy

- No Compass Rule on property boundaries or back lines
- Focus on proration for boundary establishment
- Future: Grant Boundary method (hold angles, scale distances only)

## Version

Current: v6 - Full line and curve proration with drawing capabilities