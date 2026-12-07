# Split Tracks at Data Gaps

MoveApps

Github repository: https://github.com/tavakol5272/Split_Tracks_at_Data_Gaps

## Description
Gives an overview of the fix rate and the data gaps of each track, helps to choose what counts as a large gap, and splits the tracks into separate segments at these gaps. Regular, scheduled gaps (e.g. tags switched off every night) can be recognised and kept within a segment.

## Documentation
Tracking data often contain periods without locations: the tag may have poor reception while the animal is in a den or in dense vegetation, the tag may be switched off during the night, or the same animal may have been tagged again months or years later. Many analyses give misleading results when they bridge such gaps, but what counts as a "large" gap depends on the question: for some analyses a few hours are already too long, for others only weeks or months matter.

This App helps to make an informed choice. For every track it shows the usual time between two locations (the fix rate), how many gaps there are, how long they are, and when they happen. A histogram shows all time intervals of a track, which usually makes the normal fix rate, night-time breaks, reception gaps and very long breaks visible as separate groups. The App also proposes a threshold for each track based on these groups.

The user decides which gaps split a track: gaps that are much longer than the track's usual fix rate, gaps longer than a fixed number of hours, and very long gaps (e.g. of several weeks) that should always split. Gaps that occur at about the same time every day and have about the same length, such as night-time switch-offs of the tag, can be recognised and kept within a segment. For each gap, the App can show where the animal was before and after it on a map and how far apart these locations are.

The tracks are then split at the chosen gaps, and every part becomes its own track for the following Apps in the Workflow. Very short parts can be marked or removed. Tables and plots can be downloaded.

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group and any kind of tracking device.

#### Required data properties
The App should work for any kind of location data. The locations of each track must be ordered by time. Tracks need at least a few locations to calculate a meaningful fix rate and suggested threshold.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
The following files can be downloaded optionally (to disk):

`Split_Tracks_overview_<date>.csv`: by clicking the `Overview table (CSV)` button. One row per original track with number of locations, start and end time, median time lag, suggested and applied threshold, number of gaps (all, splitting, scheduled), shortest and longest gap, number of segments and number of small segments.

`Split_Tracks_gap_list_<date>.csv`: by clicking the `Gap list (CSV)` button. One row per gap with track, start and end time, duration (hours), distance between the locations before and after the gap (metres) and gap type.

`Split_Tracks_segments_<date>.csv`: by clicking the `Segment table (CSV)` button. One row per new segment with the new track ID, original track, segment number, start and end time, number of locations, whether it is flagged as small, and the length of the gap before it.

`Split_Tracks_plots_<date>.pdf`: by clicking the `Plots (PDF)` button. The timeline of the selected tracks followed by one time-lag histogram per selected track.

All times are in UTC.

### Settings
`Tracks` (tracks): tracks shown in the tables and plots. All tracks are selected by default. The `Select All` and `Unselect All` buttons select or unselect all tracks. This selection only affects the display; all tracks are always processed and passed on.

`Gap if the time lag is longer than k x the track's median time lag (k)` (k_median): a time lag counts as a gap if it is longer than k times the median time lag of the track. Default: `10`.

`... and longer than (hours)` (min_gap_h): a gap must also be longer than this. Unit: `hours`. Default: `3`.

`Always split at gaps of at least (days)` (max_gap_d): gaps of at least this length always split the track, also if they are scheduled. Unit: `days`. Default: `30`.

`Use the suggested threshold of each track instead of k (rule of thumb)` (use_suggested): if checked, the suggested threshold of each track is used instead of k x median time lag (still at least `min_gap_h`). Default: unchecked.

`Do not split at scheduled (regular, e.g. night-time) gaps` (ignore_scheduled): if checked, gaps recognised as scheduled do not split the track. Default: checked.

`Tolerance for start time and length (minutes)` (sched_tol_min): how much the start time of day and the length of gaps may differ to count as the same scheduled pattern. Unit: `minutes`. Default: `60`.

`Minimum share of tracking days with this gap (0-1)` (sched_min_prop): the gap pattern must be found on at least this share of the days of the track to count as scheduled. Default: `0.5`.

`Flag segments with fewer locations than` (min_seg_n): segments with fewer locations are flagged as small. Default: `5`.

`Remove flagged small segments from the output data` (drop_small): if checked, the locations of small segments are removed from the data passed on. Default: unchecked.

`Apply Changes`: until it is clicked for the first time, the results follow the settings directly; afterwards, changed settings are used only after clicking this button.

`Track` (hist_track), in the tab "Time lags": track shown in the histogram.

In the tab "Gap list", clicking a row shows this gap in the tab "Gap detail": a map of the locations 48 hours before and after the gap, with a dashed line connecting the last location before and the first location after the gap, and a plot of the time lags around the gap.

### Changes in output data
Each track is split into segments, which become the tracks of the output data. The new track ID column is `segment_track_id`, with values `<original track ID>_seg<number>`; tracks without splitting gaps get `_seg1`. The track attributes of the original track are copied to each of its segments.

The following columns are added to the location data:
- `original_track_id`: ID of the original track.
- `segment_nr`: number of the segment within the original track.
- `segment_n_locs`: number of locations of the segment.
- `segment_small`: `TRUE` if the segment has fewer locations than `min_seg_n`.
- `gap_before_h`: length (hours) of the gap before the first location of a segment; empty for all other locations.

The order of the locations, the projection and the timestamps (UTC) are not changed. Locations are only removed if `drop_small` is checked.

### Errors and null handling
**Input data:** If the locations are not ordered by track and time, or the timestamps are not date-times, the App stops with an error message; it does not reorder the data.

**Settings:** If a setting is empty or outside its allowed range, a red message is shown under `Apply Changes`, and the input data are passed on without splitting.

**Track selection:** If no track is selected, a red message is shown and the plots and tables stay empty; the data are still processed and passed on.

**Small segments:** If all segments are smaller than `min_seg_n` and `drop_small` is checked, no segment is removed and a warning is written to the log.

**Repeated use:** If the input data were already split by this App, the added columns are overwritten (with a warning in the log) and the segments are split again.

**Locations without coordinates:** They are used for the time lags, but the distance across a gap is empty and they are not shown on the gap map.

### Technical details
- Time lags and distances to the next location are calculated per track with `move2::mt_time_lags()` and `move2::mt_distance()`; the new track IDs are set with `move2::mt_set_track_id()`, which also copies the track attributes to each segment.
- The threshold of a track is `max(k_median x median time lag, min_gap_h)`; the median is calculated from time lags larger than 0.
- The suggested threshold is a rule of thumb of this App, not a published method: among the time lags at or above the median, the widest empty stretch between consecutive values on a log10 scale is found, and its middle is suggested.
- Scheduled gaps are detected per track among the gaps longer than the threshold (and shorter than `max_gap_d`): the most common combination of start time of day (UTC) and gap length is found, and all gaps within `sched_tol_min` of it count as scheduled if they occur on at least `sched_min_prop` of the days of the track. Only one scheduled pattern per track is detected.
- All tracks are processed independently. Time lags and distances are calculated once when the App starts; changing the settings only repeats the gap classification.