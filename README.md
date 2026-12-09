# Split Tracks at Data Gaps

MoveApps

Github repository: https://github.com/tavakol5272/Split_Tracks_at_Data_Gaps

## Description
Shows the resolution and the data gaps of each track, helps to choose what counts as a large gap, and splits the tracks into separate segments at these gaps. Regular, scheduled gaps (e.g. tags switched off every night) can be recognised and kept within a segment.

## Documentation
Tracking data often contain gaps without locations, e.g. from poor reception, tags switched off at night, or animals tagged again later. Many analyses give misleading results when they bridge such gaps.

The user chooses one gap length for all tracks, and every time lag longer than it splits the track. A histogram of the time lags, with the resolution and a suggested gap length, helps to choose it. Regular gaps that occur at about the same time every day, such as night-time switch-offs, can be recognised as scheduled and kept within a segment. Every segment becomes its own track in the output data, and segments with very few locations are flagged.

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group and any kind of tracking device.

#### Required data properties
The locations must be ordered by track and time.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
Optional downloads, always for all tracks (times in UTC):

`Split_Tracks_overview_<date>.csv` (`Overview (CSV)` button): one row per track with its resolution, gap length, number of gaps and segments.

`Split_Tracks_gap_list_<date>.csv` (`Gap list (CSV)` button): one row per gap at which a track is split, with its start, end, duration and distance across the gap.

### Settings
`Split at gaps longer than` (gap_value, gap_unit): one gap length for all tracks; every time lag longer than it splits the track. Default: calculated from the data. Empty: the tracks are not split. **Tip:** in the histogram, choose a gap length in an empty space between groups of bars.

`Do not split at scheduled (repeating, e.g. night-time) gaps` (ignore_scheduled): scheduled gaps do not split the track. Default: checked.

`Flag segments with fewer locations than` (min_seg_n), under `More settings`: such segments are flagged as small. Default: `5`.

`Apply Changes`: changed settings are only used after clicking this button.

`Show track` (track_sel): shows one track or `All tracks` (default). All tracks are always processed.

The App has two tabs:
- `Gap length`: a histogram of the time lags, coloured by gap type, with the chosen (red) and, for one track, the suggested (dashed) gap length; below it a timeline of the segments.
- `Gaps`: the list of the gaps at which the tracks are split. Clicking a row shows the time lags 24 hours to 1 month before and after that gap.

### Changes in output data
Each segment becomes a track, with the new track ID column `segment_track_id` (`<original track ID>_seg<number>`). The original track ID and the track attributes are kept, and the track data get `segment_small` (`TRUE` if the segment has fewer locations than `min_seg_n`). No location is removed or changed.

### Errors and null handling
**Input data:** If the locations are not ordered by track and time, the App stops with an error.

**Settings:** If the gap length is 0 or negative, a red message is shown and the data are passed on without splitting. If the gap length is less than 5 x the resolution of some tracks, an orange warning names them.

**Repeated use:** Data already split by this App are split again.

**Locations without coordinates:** The distance across a gap is empty.

### Technical details
- Time lags and distances are calculated with `move2::mt_time_lags()` and `move2::mt_distance()`; the segments are set with `move2::mt_set_track_id()`. All tracks are processed independently.
- Resolution: the median time lag. If most time lags are shorter than 1 minute (bursts), the median of the longer time lags is used.
- Suggested gap length (a rule of thumb, not a published method): the middle of the widest empty stretch between the time lags above the resolution, on a log scale. The start value of the gap length is the largest suggestion of all tracks, at least 5 x the coarsest resolution.
- Scheduled gaps: among the gaps longer than the gap length, gaps with a similar start time of day (UTC) and length (within 60 minutes) on at least half of the days of a track. Up to 3 such patterns per track are found (e.g. a short evening break and the night-time switch-off). A gap length within the range of a pattern's gap lengths can make it too rare to be recognised.
