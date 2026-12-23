# HSIcal

A Shiny companion for hyperspectral core-scanning sessions on a Specim rig. Before a scan
it works out where the camera goes and what to type into Lumo. After it, it treats every
scan the same way — whether taken to test the geometry, confirm it, or keep it — turns
one capture into one metadata sidecar, screens raw captures for clipping, and keeps track
of which captures in a campaign are still unlogged.

HSIcal **owns no schema of its own**. The sidecar's structure, serialization, and
validation belong to [HSItools](https://github.com/mzarowka/HSItools); HSIcal is an
argument collector for `HSItools::hsi_create_metadata()` and a thin wrapper around
`hsi_write_metadata()` / `hsi_read_metadata()`. It never processes spectral data — no
reflectance, no masking, no co-registration. Raw digital numbers are read in two places, the
Saturation panel (display and screening) and the Ruler panel (display only), and no spectral
value read there is written anywhere.

## Installation

```r
# install.packages("pak")
pak::pak("mzarowka/hsical")
```

HSItools is pulled in automatically. It is not on CRAN, and HSIcal currently needs its
**development branch** (`>= 0.5.3.9004`, for `hsi_check_saturation()`); the `Remotes` pin
in `DESCRIPTION` takes care of that. After reinstalling either package, **restart R** — a
running session keeps the old HSItools loaded.

## Usage

```r
hsical::run_app()
```

On a rig PC, a one-double-click desktop launcher is available under
`system.file("launch", package = "hsical")` — see its README for setup.

## What it does

### Setup panel

Used before scanning. Pick a calibrated lens and give:
- the table height;
- the exposure;
- one of the FOV, the pixel size or the camera-holder position;
- optionally a frame rate, and the scan's start and stop.

It answers:

- **where to set the holder**, to the whole mm the ruler can be read to;
- **the FOV to type into Lumo**: the one that rounded holder really gives, not the one
  asked for;
- **the frame rate**: the highest the exposure allows, rounded down to a multiple of 5 Hz,
  or to a whole number when no multiple of 5 keeps the pixels square. It is capped where the
  camera starts dropping frames (VNIR 30 Hz). A typed rate is checked against the allowed window instead;
- the pixel size, the frame-rate window, the longest exposure at that rate, and the longest
  exposure that still gives square pixels at the tray's slowest speed;
- the tray speed and the scan time;
- **where the sample goes**: a picture of the sample tray with the FOV shaded around its 90 mm
  centre mark, and the width that fits. The outer 6 mm on each side is shaded lighter because the
  camera can sit a few mm off the tray's middle. Guidance only: it never warns.

"How to read the heights" opens three labelled photos showing where the holder and table
scales start and which edge to read.

Warnings mark a holder or table outside its range, an exposure below the camera minimum, a
frame rate outside the window, an FOV outside the calibrated range, and a provisional
calibration.

The panel stands alone. It writes nothing: no sidecar, and nothing carried into the Scan panel,
which fills itself from the capture's own files after the scan.

### Scan panel

With nothing loaded, the panel shows **Before you start**: short reminders for the things
no header records — pausing Windows Update on the scan PC, placing the label, walking the
motor to the start and stop, setting exposure with headroom, running and copying the
white-reference session. They are reminders, not a checklist: nothing is ticked or stored,
and they disappear as soon as a capture is loaded.

Load one capture `.hdr` and HSIcal discovers the rest of the scan folder — the
`WHITEREF` and `DARKREF` siblings and the Lumo `.log` matched by the capture's own name —
from that single pick, and autofills what the files already know (`lines`, `samples`,
`bands`, integration times, frame rate, binning, lens and calibration pack, dropped frames,
and the full wavelength / FWHM axes). Loading describes the capture: a value its files do not
provide is cleared, never carried over from the previous capture.

**Dropped frames are flagged**, not just filled in: the discovery list states the count and
share of recorded frames (in red when any were lost), and a notification appears at load.
From the capture's own scan clock it also says whether the stage kept moving through the gap,
what the true pixel size would be, and where the missing lines sit — as information only.
`yres` in the sidecar is always scan length ÷ recorded lines. A capture that dropped frames
should be rescanned, and judged at the rig while the core is still on the stage.

A scan is **five numbers**: lines, samples, start position, stop position, and field of
view. Everything else is derived and shown live, never typed:

- scan length and estimated scan time,
- along-track (`yres`) and across-track (`xres`) pixel size in µm,
- the ideal FOV that would square the pixels,
- the aspect ratio, with a three-tier indicator (square 0.95–1.05 / nearly square
  0.90–1.10 / not square — adjust FOV).

The remaining sidecar fields (session, instrument, acquisition, QC) are filled in as
needed, then **Save sidecar** writes one flat YAML file per capture, `<name>.yaml` in the
scan folder by default. Session-stable fields carry forward between saves; **Clear session**
resets them.

### Ruler panel

Measures the pixel size from the rulers lying in the image, for the capture loaded on the Scan
panel. The whole scan is a strip on the left; click it to move the full-resolution view (one
band: 550 nm VNIR, 1300 nm SWIR). Click a tick, type its value in mm, press Enter. At 550 nm red
print shows as dark as black print; no SWIR band shows red print, so there use the inch numbers
to see where on a tape you are (4 in = 101.6 mm).

| Ruler | Fit | Marks needed | Gives |
|---|---|---|---|
| Across | cubic, mm against column | 4, spread over the width | FOV and across-track pixel size |
| Along | straight line, mm against line | 2, near both ends of the scan | along-track pixel size and scan length |

Both lengths run from the outer edge of the first pixel to the outer edge of the last. With one
mark more than needed an error estimate appears. It covers the clicks only, not the ruler's own
accuracy or its height: an across ruler has to lie at the height of the core surface. Marks far
off the fit turn red. Loading another capture clears the marks.

**Use on Scan** hands the results over, and only fills gaps:

- FOV goes into the FOV field if that is blank.
- The along-track pixel size is used if start and stop are both blank, and is saved as `yres`.
  Start and stop stay blank.

Values typed on Scan always win, including ones typed later. Scan marks what came from here with
"(ruler)". After changing marks, press the button again. Loading another capture, or saving,
clears the ruler's values from Scan.

When start/stop or FOV was typed on Scan, the panel also shows that logged value and how far the
ruler is from it, in %. More than 0.5% along or 1% across turns amber; across is looser because
the height of the ruler and the holder moves the FOV. This is only a check: it changes nothing
and never stops a save. A capture that dropped frames shows their number, because drops make the two
disagree.

**Add to marks.csv** keeps the marks: scan, band, position, value and who clicked, one row each,
in a `marks.csv` beside the capture folders. Marks already added are not added twice. The `note`
column says `across` or `along`, and `row_or_col` is the mark's own position on the other axis.

### Review panel

Load a `.yaml` sidecar back, edit any field in place, and save. Spectral axes and the
schema version are shown read-only and carried through untouched. HSItools validates on
write, so an out-of-range edit aborts with its own message.

### Saturation panel

A screen of the loaded capture's raw digital numbers against a limit (default 97.5% of the
16-bit ceiling), computed by `HSItools::hsi_check_saturation()`. Drag on the decimated
preview to screen a region of interest and keep the tray and tape out of the count; screen
every Nth band to trade time for a lower-bound count.

After a screen, **clipped pixels are washed over the preview in red**, darker where more of
the area clips. The percentage says how much; the map says where — clipping on the specimen
means recapture, clipping confined to the tray or a column of hot pixels means screening a
tighter region instead.

Screen the capture that matters: the in-capture `WHITEREF` is taken at the specimen's
integration time and clips by design, so load the white-reference session itself to judge
the reference.

### Inventory panel

Point it at a campaign or core folder and it lists every capture under it, oldest first:
sensor, raster size, integration time, which references and log are present, the
white-reference session, and whether a sidecar has been written. The summary line counts
what is still unlogged. Headers and file names only — no capture is opened, so it is safe
to run while a scan is in progress.

The white-reference session is looked for **inside the capture first** — a copy under
`<capture>/whiteref/` — and beside it second, for older layouts. Several different copies
in one capture are reported as ambiguous rather than resolved silently. Captures reached
twice through a Windows junction are listed once.

**The odd one out is flagged.** Within a session (one sensor, one acquisition date, three or
more captures), a capture whose white-reference integration time, binning or calibration pack
differs from the session's usual value is marked in amber, with what the others use — a
30 ms white reference among 3 ms ones, say. The specimen integration time is shown but not
flagged, since it legitimately changes from core to core.

**Load** puts any row on the Scan panel exactly as picking its `.hdr` would.

## Lab conventions it assumes

- Lumo capture folders: `<scan>/capture/` holding the capture `.hdr`/`.raw`, its
  `WHITEREF_`/`DARKREF_` siblings and the `.log`.
- White-reference sessions are named `WR_yyyy-mm-dd` (Lumo appends its own timestamp),
  the original kept in the country's `_WHITEREF/<sensor>/` folder and a copy placed in each
  capture's `whiteref/` folder. Older captures name sessions in many other ways; the
  Inventory recognises `WR` anywhere in a name as a separate token.
- Lumo folder names and header times are in **UTC**.
- The table is moved to the sample's height, so the table ruler reading is the height of
  the sample surface.
- Lens names are spelled exactly as in Lumo's calibration-pack file names: `OL50`,
  `OLE18.5`, `OLES30`, `OLESMacro`.

## Lens calibrations

The Setup panel reads `inst/extdata/lenses.csv`, one row per camera + lens. Every length in
it is in mm, and the field of view follows

    FOV = a + b × (holder − table)

The FOV is the ruler width between the outer edges of the first and last pixel: a cubic is
fitted through ruler marks clicked across the image, and read edge to edge.

| Column | Meaning |
|---|---|
| `camera`, `lens`, `lens_serial` | Sensor type, objective, and the serial from the calibration pack (read as text, to keep leading zeros) |
| `samples` | Pixels across the track |
| `a_mm`, `b_mm_per_mm` | The FOV rule |
| `holder_*_mm`, `table_*_mm`, `fov_*_mm` | Usable holder and table ranges; the calibrated FOV range |
| `readout_ms`, `exposure_min_ms`, `fps_max` | Camera timing; an empty value means not measured |
| `tray_speed_min_mm_s` | The tray's slowest speed |
| `status`, `calibrated`, `note` | Validated or provisional, the date, and how it was measured |

Adding a lens means adding a row. Lenses without a row are not offered.

## Output

One flat YAML sidecar per capture, written by HSItools (schema `1.1.0`, 32 fields, only
`name` required; absent fields are `NULL`). Illustrative excerpt:

```yaml
schema_version: '1.1.0'
name: LAZ-26_01-01
sensor_type: SWIR
manufacturer: Specim
lens: OLES30
calibration_pack: 472194_OLES30_20250422_calpack_BPR.scp
session_id: LAZ-26-S1
operator: Jane Doe
campaign_prefix: LAZ-26
dataset_name: 01-01
nrow: 1200
ncol: 384
nlyr: 271
xres: 62.5
yres: 62.4
aspect_ratio: 0.9984
fov_mm: 24.0
et_target_ms: 10.0
et_white_ms: 3.0
dropped_frames: 0
wavelengths: [999.70, 1005.33, ...]
fwhm: [5.63, 5.63, ...]
```

`calibration_pack` stores the file name only; the lens is read from it, matched by name. The full
field-by-field definition — types, ranges, and each field's GUI source — is the HSItools
interface contract, not restated here.

## Dependencies

shiny · bslib · bsicons · shinyFiles · purrr · cli · terra · HSItools (dev)
