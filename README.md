# Split Tracks at Data Gaps

MoveApps

Github repository: https://github.com/tavakol5272/Split_Tracks_at_Data_Gaps

## Description
Shows the resolution and the data gaps of each track, helps to choose what counts as a large gap, and splits the tracks into separate segments at these gaps. Regular, scheduled gaps (e.g. tags switched off every night) can be recognised and kept within a segment.

## Documentation
Tracking data often contain periods without locations: the tag may have poor reception while the animal is in a den or in dense vegetation, the tag may be switched off during the night, or the same animal may have been tagged again months or years later. Many analyses give misleading results when they bridge such gaps, but what counts as a "large" gap depends on the question: for some analyses a few hours are already too long, for others only weeks or months matter.

This App helps to make an informed choice. For every track it estimates the resolution (the usual time between two locations, also for tags that record in bursts) and suggests a gap length. Two plots help to choose the gap length: a histogram of all time lags, in which the normal sampling, night-time breaks, reception gaps and very long breaks usually appear as separate groups, and a curve of the number of segments for every possible gap length, in which flat parts are safe choices. A timeline shows where the tracks are split. All of this can be viewed for one track or for all tracks together.

The user chooses one gap length for all tracks: every time lag longer than it splits the track. Gaps that occur at about the same time every day and have about the same length, such as night-time switch-offs of the tag or a shorter break before them, can be recognised as scheduled and kept within a segment. For each splitting gap, the time lags before and after it can be shown, to see whether the tag stopped suddenly or the locations became gradually fewer.

The tracks are then split at the chosen gaps, and every part becomes its own track for the following Apps in the Workflow. Segments with very few locations are flagged, so they can be removed later if needed. The tables can be downloaded.

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group and any kind of tracking device.

#### Required data properties
The App should work for any kind of location data. The locations must be ordered by track and time. Tracks need at least a few locations to estimate a meaningful resolution and suggested gap length.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
The following files can be downloaded optionally (to disk). They always contain all tracks, independent of the track shown:

`Split_Tracks_overview_<date>.csv`: by clicking the `Overview (CSV)` button. One row per original track with the number of locations, start and end time, resolution and burst interval (hours), suggested and applied gap length (hours), whether the gap length is less than 5 x the resolution, the number of gaps longer than the gap length (all, splitting, scheduled), the shortest and longest of these gaps (hours), the number of segments and the number of small segments.

`Split_Tracks_gap_list_<date>.csv`: by clicking the `Gap list (CSV)` button. One row per gap at which a track is split (scheduled gaps that do not split are not listed), with gap number, gap type (`split` or `split (scheduled)`), track, start and end time, duration (hours) and the distance between the locations before and after the gap (metres).

All times are in UTC.

### Settings
`Split at gaps longer than` (gap_value, gap_unit): one gap length for all tracks; every time lag longer than it splits the track. Unit: `seconds`, `minutes`, `hours`, `days`, `weeks` or `months (30 days)`. Default: calculated from the data when the App is opened (see Technical details). If left empty, the tracks are not split.

`Do not split at scheduled (repeating, e.g. night-time) gaps` (ignore_scheduled): if checked, gaps recognised as scheduled do not split the track. Default: checked.

`Flag segments with fewer locations than` (min_seg_n): segments with fewer locations are flagged as small in the output data. If left empty, no segment is flagged. Default: `5`.

`Apply Changes`: the settings are read when the App is opened (stored settings are used); after that, changed settings are only used after clicking this button. A note is shown while changed settings are not yet applied.

`Show track` (track_sel): dropdown above the tabs to show one track or `All tracks` (default). It only changes what is shown; all tracks are always processed and passed on.

The App has three tabs:
- `Overview`: one row per track with the resolution, the suggested gap length, the number of splitting and scheduled gaps, the number of segments (and small segments) and a check whether the gap length is less than 5 x the resolution of the track.
- `Gaps`: the list of the gaps at which the shown track(s) are split. The time lags around the selected gap (the first gap by default; click another row to change it) are shown below the table, for `24 hours`, `48 hours` (default), `7 days` or `1 month (30 days)` before and after the gap. The selected gap is shaded, its start is labelled in the plot and its start, end, length and type are given above the plot. For tracks recorded in bursts, the time lags within bursts (shorter than 1 minute) are not shown.
- `Plots`: one of two plots, chosen with the buttons above it, and the timeline of the segments.
  - `Histogram of time lags`: all time lags of the shown track(s) on a log scale, coloured by gap type, with the chosen gap length and, for one track, the suggested gap length.
  - `Number of segments per gap length`: how many segments the shown track(s) would have for each possible gap length, with the chosen and suggested gap length. Gap lengths of less than 5 x the resolution are shaded grey. The lengths of the scheduled gaps are shown as blue bands; if they are not split, a dashed line shows the number of segments if they were split.
  - The timeline shows the segments of each shown track in alternating colours, small segments in red, and the scheduled gaps as marks.

### Changes in output data
Each track is split into segments, which become the tracks of the output data. The new track ID column is `segment_track_id`, with values `<original track ID>_seg<number>`; the numbers are padded with zeros to the same width within a track (e.g. `_seg01` to `_seg12`), and tracks without splitting gaps get `_seg1`. The column with the original track ID is kept in the location data.

The track attributes of the original track are copied to each of its segments, and the following column is added to the track data:
- `segment_small`: `TRUE` if the segment has fewer locations than `min_seg_n`.

No location is removed, and the order of the locations, the projection and the timestamps are not changed.

### Errors and null handling
**Input data:** If the locations are not ordered by track and time, or the timestamps are not date-times, the App stops with an error message; it does not reorder the data.

**Settings:** If the gap length is 0 or negative, or `min_seg_n` is smaller than 1, a red message is shown under `Apply Changes`, and the input data are passed on without splitting. If the gap length is empty, the tracks are not split (each track becomes one segment). If the gap length is less than 5 x the resolution of some tracks, an orange warning is shown, because normal sampling breaks of these tracks may then be split.

**Repeated use:** If the input data were already split by this App (track ID column `segment_track_id`), the segments are split again and get IDs like `<segment ID>_seg1`; `segment_small` is overwritten (with a warning in the log).

**Locations without coordinates:** They are used for the time lags, but the distance across a gap is empty.

### Technical details
- Time lags and distances to the next location are calculated per track with `move2::mt_time_lags()` and `move2::mt_distance()`, once when the App is opened; changing the settings only repeats the gap classification. The new track IDs are set with `move2::mt_set_track_id()`, which also copies the track attributes to each segment.
- Resolution (a rule of thumb of this App): if at least half of the time lags of a track are shorter than 1 minute and the longer time lags occur at least 6 times per day on average, the track is treated as recorded in bursts; the resolution is then the median of the longer time lags and the burst interval the median of the shorter ones. Otherwise the resolution is the median time lag. Time lags of 0 are ignored.
- Suggested gap length (a rule of thumb of this App, not a published method): among the time lags at or above the resolution, the widest empty stretch between consecutive values on a log10 scale is found, and its middle is suggested. It is only shown, not applied.
- Start value of the gap length: the largest suggested gap length of all tracks, but at least 5 x the coarsest resolution, rounded to 2 significant digits in a readable unit. It is only used if no gap length was stored.
- Scheduled gaps are detected per track among the gaps longer than the gap length: the most common combination of start time of day (UTC) and gap length is found (in steps of 60 minutes), and all gaps within 60 minutes of it in start time and length count as scheduled if they occur on at least half of the days of the track. These gaps are then set aside and the search is repeated, so that up to 3 patterns per track can be found (e.g. a short break in the evening and the night-time switch-off). The search stops at the first pattern that does not occur on at least half of the days.
- Because scheduled gaps are only searched among the gaps longer than the gap length, a gap length within the range of lengths of a scheduled pattern can make the pattern too rare to be recognised; its gaps then split the track. The `Number of segments per gap length` plot shows this as a short rise of the curve.
- All tracks are processed independently.
