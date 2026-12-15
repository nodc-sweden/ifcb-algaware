# algaware (development version)

## Performance

- Loading a cruise is much faster. Each H5 classification file was opened
  twice, and closing it forced a full garbage collection every time, which
  made up most of the loading time (about 100 seconds for 150 bins in a
  test, now about 3). The files are now read in a single pass.
- Per-class mosaics in the report ("Include per-class mosaics") extract only
  the images they show. Every image of a top taxon used to be extracted
  first, which meant tens of thousands of PNGs for a blooming taxon.
- The gallery, the mosaics, the front page designer and the Samples tab no
  longer search the whole raw data folder for every sample they need; the
  file of a sample is looked up directly.
- Loading CTD data parses each CNV file once instead of twice.
- A data load no longer asks the dashboard a second time for the cruise's
  image counts; they are taken from the metadata already fetched.
- Classification files are located with one lookup per year on the
  classification path instead of one per sample.
- The SHARK station register is read once per session rather than on every
  summary update, and saving annotations for many samples writes the class
  lists in one statement.

## Bug fixes

- "Make Report" now updates the summaries before building the report. When
  it was clicked straight after corrections, without first opening another
  tab, taxa introduced by the corrections were placed in the "Other" group
  in the heatmap, the pie map and the AI text.
- A FerryBox folder without data for the cruise (or one that does not
  exist) no longer stops the cruise from loading. The cruise loads without
  FerryBox chlorophyll and a warning says why.
- A data load that fails halfway leaves the previously loaded cruise
  untouched. It could leave the new cruise's metadata together with the
  previous cruise's summaries.
- The gallery's measure tool was wrong for images taller than the 120-pixel
  thumbnails: they are drawn scaled down, and the scaling was not taken
  into account, so large cells and chains measured too short.
- CTD and LIMS data loaded for one cruise is removed when a cruise from
  another period is loaded, instead of ending up in the new cruise's report.
- A BY20 Fårödjupet CTD cast is no longer taken for BY2 Arkona. In the CTD
  chlorophyll map, BY2 could appear at BY20's position, with a 0-20 m
  average that mixed both stations' profiles.
- CTD casts and LIMS samples from Tröskeln Ålands hav are no longer taken
  for Släggö, which gave Släggö an extra profile in the CTD plots.
- Loading CTD data without the `oce` package installed reported "No matching
  stations found". The missing package (and `patchwork`, needed for the
  figures) is now named, with the command to install it.
- In the Samples tab, excluding or including samples sent the table back to
  its first page, and the row selection was never cleared. Both are fixed.
- The front page designer kept showing images of the previous cruise, or of
  samples excluded since, and one re-roll put them back into the mosaic.
  The picked images are now reset with the data.
- The pie map sized the pie of a station visited twice from the sum of both
  visits. It now uses the mean per visit.
- Incremental metadata fetches lost values arriving in a column that was
  empty when the cache was written, for example a cruise number or tag
  assigned later. They became `NA` until the cache was cleared.
- A custom class added without a scientific name was lost, with its HAB,
  italic and diatom settings, when the corrections file was imported again.
- Importing a corrections file no longer keeps rows for images that are not
  part of the loaded data in the corrections log.
- The Validate sidebar listed the non-biological classes as "classes
  unclassified" as soon as a cruise was loaded, and listed different classes
  after importing corrections. It now shows the number of unclassified
  images per class, taken from the corrections log.
- A station visited twice on the same date no longer breaks the heatmap and
  bar chart; the two visits share a column showing their mean.
- The bloom notes in the AI summary prompt took the month of the cruise from
  an arbitrary row. Bloom seasons are now judged per station visit, which
  matters for cruises that span a month boundary.
- Changing the non-biological classes or pixels per micron in Settings now
  updates the summaries and plots of the loaded cruise.
- A sample with feature files of two versions is no longer counted twice.
- "Download Report" and "Download Corrections" are only shown when there is
  something to download. Clicked too early, they saved an error page.

## Minor improvements

- The progress bar names the step during a data load (raw data, features,
  classification files).
- The unused "Raw Data Path" setting is removed from the Settings dialog.
- The report's cruise dates follow the included samples when microscopy
  samples extend the period.

## Dependencies

- Five packages are no longer imported: `tidyr`, `readr`, `viridis`,
  `cmocean` and `rnaturalearth`. The suggested `rnaturalearthdata`, which
  the maps could not be drawn without, is no longer needed either: the
  coastline of Swedish waters is bundled with the package (Natural Earth,
  public domain; see `data-raw/coastline.R`).
- New exported function `refresh_station_summaries()`, used by the app to
  recompute the summaries from the session state.

# algaware 0.5.0

## New features

- Anthropic Claude is available as a third LLM provider for AI-generated
  report text. Set `ANTHROPIC_API_KEY` to enable it (default model
  `claude-opus-5-5`, override with `ANTHROPIC_MODEL`). Like OpenAI, Claude
  generates the station descriptions in parallel. When several keys are
  set, the provider is selectable in the Report tab.
- The Validate sidebar has a new "Class threshold" slider for adjusting the
  classifier threshold of the class shown in the gallery. Raising it moves
  images scoring below the new threshold to `"unclassified"`; lowering it
  returns unclassified images whose top-scoring class it is. A live preview
  counts the images that would move and dims them in the gallery before you
  click "Apply". Thresholds apply per class across all loaded samples, the
  trained thresholds are read from the H5 classification files, and manual
  corrections always take precedence. Adjusted classes are listed with a
  reset link each, so a class emptied by a high threshold can still be
  restored. The slider is disabled when the H5 files lack thresholds or
  come from different classifiers.
- Threshold adjustments are saved in the corrections CSV ("Download
  corrections", the report's corrections export and the autosave) as extra
  rows marked by a new `record_type` column (`"correction"` or
  `"threshold"`), with the trained and applied threshold and the number of
  images moved. "Import corrections" restores them together with the
  corrections, replacing the session's adjustments; thresholds saved for a
  different classifier are skipped with a note. Files from earlier versions
  import as before, with all thresholds at their trained values.
- Adjusted class thresholds are listed in the report's data summary table,
  next to the classification model.
- The gallery has a "Sort by score" toggle that shows the lowest classifier
  scores first, to review borderline images.
- `read_h5_classifications()` now also returns `class_auto`, the
  top-scoring class before thresholding, and the new `read_thresholds()`
  reads the trained per-class thresholds.
- Stations the IFCB did not sample, such as a whole coast, can be filled in
  from qualitative light microscopy samples. Upload the Plankton Toolbox
  `.xlsx` exports under "Microscopy samples" in the Report panel; each file
  is listed as used or skipped with the reason (IFCB data for the station
  takes precedence; unknown stations, samples dated more than 7 days outside
  the cruise and duplicates are skipped). Used samples get their own station
  section marked "(microscopy)", are covered by the summaries, and are named
  in the introduction and Table 1, but are left out of every figure. The LLM
  describes them qualitatively from the 1-5 abundance classes and does not
  compare them numerically with IFCB stations. Microscopy taxa are matched
  against WoRMS and the IOC-UNESCO list of harmful algae, so potentially
  harmful taxa are marked with an asterisk. New functions:
  `read_microscopy_sample()`, `load_microscopy_samples()`,
  `select_gap_samples()` and `enrich_microscopy_taxa()`.

## Bug fixes

- For a cruise with stations on only one coast, the AI-generated summary
  now covers only that coast. The prompt previously asked for one paragraph
  per region regardless, which could lead the LLM to describe the coast
  that had no data.
- Support for the V7 classifier (223 classes): the taxa lookup gains the
  41 V7 classes it lacked, including renamed V6 classes (e.g.
  `Amphidinium_Katodinium`, `Fragilaria_spp`) and new taxa such as the
  potentially harmful *Dinophysis caudata*. Names, AphiaIDs, groups and the
  diatom carbon formula now resolve offline for every V7 class. Rows for
  classes no longer in V7 are kept for older classifications.
- `Mixed` (V7's spelling of `mixed`) and `Faecal_pellet` are now
  non-biological by default. Saved settings from earlier versions get both
  added once on the next start; remove them in Settings to opt out.
- H5 files copied from the classification path are now cached per source
  folder (`<local storage>/classified_sources/<source path>`), so switching
  the classification path to another classifier's output (e.g. from a `V6`
  to a `V7` folder) no longer reuses files copied from the previous one.
  `<local storage>/classified/` is now only read when no classification
  path is set; files earlier versions copied there are otherwise unused and
  can be deleted.
- H5 files of bins with a single image are read correctly; they were
  skipped with a "dim(X) must have a positive length" warning.
- Empty H5 files, written by ifcb-classify for bins without images, are
  skipped quietly and no longer disable threshold adjustment for the whole
  cruise.
- The classification model shown in the report is read from the loaded
  cruise's own H5 files, skipping files without a classifier name, instead
  of from the first file in the local folder.

# algaware 0.4.0

## Bug fixes

- Backfilled `"unclassified"` rows now carry the annotator name configured
  in the app instead of the hardcoded `"algaware"`. Unreviewed rows remain
  identifiable by `is_manual = 0`. Rows already stored with annotator
  `"algaware"` are left unchanged.
- The grey background fill of report mosaics now matches the actual image
  backdrop. A channel-indexing bug made the fill color the median of each
  image's top pixel rows instead of the whole-image median, producing too
  bright backgrounds for instruments with a bright top-edge artifact (e.g.
  the west coast mosaics). A fractional median could also silently replace
  the fill with the bright `#F0F0F0` fallback; medians are now rounded.
- The heatmap's phytoplankton-group facet column was a *named* factor (names
  leaked from the group lookup), which Shiny serialized into the plot
  coordmap and jsonlite flagged with one "asJSON(keep_vec_names=TRUE)"
  deprecation message per facet panel on every render of the Plots tab.
  The names are now stripped; the console noise is gone and the coordmap
  stays a JSON object under future jsonlite versions.
- The per-class diatom decision (which selects the diatom vs non-diatom
  carbon conversion formula) is now driven by a curated `is_diatom` column
  in the bundled taxa lookup, seeded once from WoRMS and cross-checked
  against the local genus list (`data-raw/seed_taxa_lookup_is_diatom.R`).
  Previously the decision relied on a live WoRMS lookup at load time with a
  hardcoded genus pattern list as fallback, so a WoRMS outage silently
  switched uncovered diatom classes to the non-diatom formula (roughly 3x
  higher carbon for typical diatom cell volumes). WoRMS is now only
  consulted for classes missing from the lookup, so carbon estimates for
  all bundled classes are deterministic and fully offline. Custom classes
  keep their "Is diatom" checkbox and are carried through
  `merge_custom_taxa()`.
- Fixed the local diatom genus fallback list: matching is now
  case-insensitive (the lowercase `"rhizosolenia"` pattern previously
  matched nothing, leaving all *Rhizosolenia* classes dependent on WoRMS)
  and missing genera were added (*Asterionellopsis*, *Attheya*,
  *Bacillaria*, *Bacteriastrum*, *Cyclotella*, *Detonula*, *Entomoneis*,
  *Gyrosigma*, *Pleurosigma*, *Lithodesmium*, *Phaeodactylum*,
  *Pseudosolenia*, *Stephanopyxis*). The list now only serves as a safety
  net for classes without an `is_diatom` flag.

## Performance

- Summary recomputation (report generation, sample exclusions, and the
  stale-summary refresh) now runs from an in-memory per-ROI biovolume cache
  built once when the data is loaded, instead of re-reading every feature
  CSV and `.hdr` file from disk each time. Per-class WoRMS diatom lookups
  are cached per session as well, so recomputing summaries after
  corrections is near-instant and works offline. The file-based path is
  kept as an automatic fallback when no cache is available.
- Fetching metadata is now incremental: the dashboard export is cached in
  local storage and subsequent fetches download only bins sampled on or
  after the newest cached day. A "Clear Metadata Cache" button in Settings
  makes the next fetch download the complete export again (use it when
  older bins were edited on the dashboard, e.g. skip flags or cruise
  numbers). The cache also resets automatically when the dashboard URL or
  dataset changes.
- Station descriptions in the report are now generated with parallel LLM
  requests on OpenAI, collapsing one round trip per station into roughly
  a single request's latency. Gemini stays sequential because of its
  free-tier rate limit.
- Maps reuse a session-cached coastline polygon cropped to Swedish waters,
  and mosaic/report image extraction skips ROI PNGs already extracted
  earlier in the session, so repeated report generation is much faster.
- Raw data and feature downloads use larger parallel chunks with a much
  shorter inter-chunk delay (previously ~2 s of idle time per 5 files),
  tunable via `options(algaware.download_parallel, algaware.download_sleep)`.

# algaware 0.3.1

## New features

- Storing annotations now backfills the remaining ROIs of each affected
  sample as `"unclassified"` with `is_manual = 0` (not yet reviewed), so
  every saved sample is fully represented in the shared annotations
  database -- the same convention as ClassiPyR's `fill_unclassified_db()`,
  which downstream analysis relies on. The backfill never overwrites
  existing annotations, so saving some images of a sample to one class and
  other images to another class later works as before. Explicitly storing
  reviewed images as `"unclassified"` is now also accepted (saved with
  `is_manual = 1`).

# algaware 0.3.0

## New features

- Corrections are now auto-saved as crash protection: whenever you navigate
  to another class or region (and on closing the app), the corrections CSV
  -- identical to the "Download corrections" export -- is written to
  `<Local Storage Path>/corrections/algaware_corrections_<date>.csv` if
  anything changed since the last save. After a crash (or after forgetting
  to download), reload the cruise data and restore the file with the
  existing "Import corrections" button. The first save of a new session
  sets any autosave left by an earlier session aside as
  `algaware_corrections_<date>_prev.csv`, so starting to validate after a
  restart cannot overwrite the file you are trying to recover.
- Corrections exports now include the `custom_is_diatom` column, so a
  re-imported custom class keeps its "Is diatom" flag (it previously came
  back as not-a-diatom). Older corrections files without the column still
  import fine, with `is_diatom` defaulting to `FALSE` as before.
- After loading data, the app now warns about near-empty bins (fewer than
  20 images), which are typically end-of-cruise IFCB cleaning-cycle samples
  of distilled water that happen to coincide with an AlgAware station. The
  warning lists the affected bins with station names and image counts,
  points to the Samples tab for exclusion, and stays on screen until closed
  so it is not missed while working elsewhere in the app.
- The report heatmaps now show which phytoplankton group each row belongs
  to: rows are split into one panel per group (Diatoms, Dinoflagellates,
  Cyanobacteria, Cryptophytes, Ciliates, Silicoflagellates, Other) with a
  coloured group label on the left, using the same colours as the pie-chart
  group map. Ciliates are grouped together in the heatmap -- including
  *Mesodinium*, which keeps its own slice in the pie charts -- via a new
  `Ciliates` group (phylum Ciliophora) in `inst/config/phyto_groups.yaml`.
  Note that SHARK4R applies the custom groups in YAML order with later rules
  overwriting earlier matches, so broad rules must come before specific ones.
  To make room for the group labels, the biovolume colour bar now sits
  horizontally above the heatmap, and with more than eight station visits
  the x-axis labels switch to a compact vertical two-line form
  (`STATION (n = X)` over the date) so they no longer overlap.

## Minor improvements and fixes

- Loading a new cruise now clears the corrections log, custom classes and
  gallery selection from the previous cruise. Before, corrections made on
  one cruise were carried into the next cruise loaded in the same session and
  ended up mixed into its exported and auto-saved corrections file.
- Station descriptions no longer fall back to the "(LLM generation failed)"
  placeholder when every image at a visit is unclassified (e.g. a near-empty
  cleaning-cycle bin); the prompt now states that no classified taxa were
  recorded.
- Heatmap row labels are HTML-escaped, so a custom class name containing
  `<`, `>` or `&` no longer aborts report generation.

- The "unclassified" classifier category is no longer passed to the LLM
  prompts, so generated station descriptions and cruise summaries no longer
  describe it as a dominant taxon. Totals, percentages and group breakdowns
  in the text are computed from classified taxa only; figures and tables
  still include the class.
- CTD fluorescence profiles now use a fixed 0-10 µg/L chlorophyll scale
  shared by all basins so profiles are directly comparable. Only when any
  value (CTD fluorescence or same-cruise bottle Chl-a, 0-50 m) exceeds
  10 µg/L does the scale grow dynamically, and that scale is then inherited
  by every region figure.
- Heatmap taxa are now ordered by phytoplankton group (Diatoms,
  Dinoflagellates, Cyanobacteria, etc.) and alphabetically within each
  group, instead of by total biovolume, in both the app and the report.
  Biovolume contribution is still shown in the stacked bar charts. When
  group assignments are unavailable the previous biovolume ordering is used.
- Fix the Samples table opening sorted by ROI file size instead of sample
  time (off-by-one column index), which scrambled the cruise-track order.
- The red-asterisk HAB legend in the report introduction is now printed only
  when a HAB-flagged taxon actually appears in the report.
- Selecting a cruise against dashboard metadata that has no cruise column
  now raises a clear error instead of silently returning (and downloading)
  the entire unfiltered dataset; rows with missing cruise or timestamp are
  dropped instead of appearing as phantom all-NA rows.
- Error messages in the data-loading sidebar no longer lose their context:
  only R's "Error in <call>: " prefix is stripped, instead of everything up
  to the last colon (which reduced e.g. a download error to "'404 Not
  Found'" without the URL).
- Fix dead class-navigation arrows after "Unclassify Selected" or
  "Unclassify Class" emptied the region's last class: the class index is
  now clamped to the shrunken class list, as "Relabel Class" already did.
- Fix extra stations added in Settings permanently breaking the app on the
  next restart: the settings loader turned the saved station list into a
  data frame, crashing data loading and the Settings tab with "$ operator is
  invalid for atomic vectors". Settings files mangled by the old code are
  repaired automatically on load.
- Fix stale gallery selections corrupting stored annotations: selections now
  clear when navigating to another class or region, and "Store Annotations"
  saves each image under its actual class instead of stamping the currently
  displayed class onto the whole selection (which could silently overwrite
  correct annotations in the database).
- Fix a crash (R session segfault) when building a mosaic from only one or
  two images, e.g. a front-page mosaic for a region with few taxa.
- Fix the report post-processing silently corrupting every non-ASCII
  character (µ, Å/Ä/Ö, –) in the generated Word document on hosts running a
  non-UTF-8 locale (e.g. servers under a C/POSIX locale). The OOXML parts
  are now read and written as raw bytes instead of through locale-dependent
  text connections.
- The "Relabel Selected" and "Relabel Class" dialogs no longer open with the
  first class preselected; confirming without picking a target previously
  relabelled images to an arbitrary class with no undo.
- Fix the Maps tab and report generation crashing with "undefined columns
  selected" when the WoRMS lookup is unavailable (offline use): the
  offline fallback produced a differently shaped phytoplankton-group table
  than the online path. `assign_phyto_groups()` now returns a plain vector
  of group names aligned with its input.
- Fix a failed cruise load leaving the app half-loaded (the new cruise's
  station metadata combined with the previous cruise's classifications),
  which could later crash summary recomputation. Loaded state is now
  committed only after processing succeeds.
- Define and export the `%||%` operator so the app works on R 4.1-4.3, where
  base R does not provide it; previously the Maps tab and metadata fetching
  failed there with `could not find function "%||%"`.
- Fix a failed summary recomputation (e.g. a missing feature file after
  excluding a sample) permanently leaving the summary tables, heatmaps and
  maps describing the previous sample set. The failure is now reported as a
  notification and recomputation retries on the next tab switch.
- Fix a failed report generation leaving the previous report downloadable
  and labelled "Report ready for download"; the download state is now
  invalidated when a new generation starts.
- Fix the biomass and phytoplankton-group maps silently discarding whole
  rows when a single value was missing: a station visit with a missing
  sample volume under-reported carbon biomass and skewed pie-chart group
  proportions, and a station missing from the SHARK register vanished
  without warning. Missing values are now tolerated per column and stations
  without coordinates are reported.
- Fix CTD casts without a parsable timestamp being silently discarded during
  cast deduplication, which removed the whole station from the CTD tab and
  the report.
- Fix double-counted biomass for stations listed twice in the SHARK station
  register with different coordinates (e.g. "G2"): the coordinate join now
  keeps a single row per station name.
- Fix report text formatting for HAB-flagged genera: an asterisk was
  inserted in the middle of full binomials ("Dinophysis* acuminata"), and
  custom classes with missing HAB/italic flags caused the literal word "NA"
  to be asterisked or italicised throughout the report.
- Fix an LLM response without text content (e.g. a refusal or safety block)
  aborting the whole report generation after all API calls completed; such
  responses now fall back to the manual placeholder text like other LLM
  errors.
- Fix the station description silently falling back to placeholder text when
  a warning-level taxon had a missing cell count (missing sample volume).
- Gallery robustness fixes: an empty image folder no longer replaces the
  gallery with an error box (the "No images to display" fallback shows
  instead); the page indicator resets when the page size changes or a new
  dataset is loaded; images that fail to load now show their "Not found"
  placeholder; and a drag-select released over empty space no longer
  swallows the next image click.
- Fix importing a corrections log re-including samples that had been
  excluded in the Samples tab, which inflated the report's image totals
  until an exclusion was toggled again.
- Fix a failed CTD reload keeping the previous cruise's CTD/LIMS data loaded
  and reportable; the CTD state is now cleared when a new load starts.
- Fix the regional CTD figure losing all x-axis labels when the last station
  in the region produced no panel (e.g. all its casts were deduplicated
  away).
- Fix closing one app session blanking the front-page mosaic thumbnails in
  all other open sessions of the same R process; the image resource path is
  now per session.
- Fix a single sample without a valid analysed volume switching the whole
  image concentration map from counts per litre to raw image counts; only
  the affected samples are now dropped (with a warning).
- Generated reports no longer accumulate in the server's temp directory, and
  two sessions generating a report in the same second can no longer
  overwrite each other's file.
- Fix duplicated station biomass in the report when using the CTD
  chlorophyll source: repeat casts with slightly different coordinates
  produced multiple chlorophyll rows per station, and the merge duplicated
  every taxon row of that station.
- Fix duplicated "Image mosaics" headings and repeated "Mosaic 1." captions
  when both regions had mosaics: the report now has a single section heading
  and continuous mosaic numbering.
- Fix the unclassified-image percentage sometimes being attached to the
  wrong station visit in the report: visit numbering is now derived once
  from the sample metadata instead of separately from two different row
  sets that could disagree when a station was visited twice.
- Fix a sample with a missing timestamp crashing the whole station
  aggregation; it is now grouped with the current visit.
- Fix feature files being re-downloaded on every reload: the cached-file
  check compared the "_features.csv" file names against bare sample IDs and
  never matched.
- Fix interrupted raw-data downloads never being retried: a sample now
  counts as downloaded only when all three files (.roi, .adc, .hdr) are
  present, and a failed download is reported in the progress status instead
  of "Raw data downloaded". Missing .hdr files previously made ml_analyzed
  unavailable, silently inflating per-litre concentrations.
- Move `yaml` from Suggests to Imports: it is required unconditionally for
  phytoplankton-group assignment, and installations without it silently
  produced reports with no group classification. A failed group assignment
  during report generation now emits a warning instead of being swallowed.
- Fix LLM prompt assembly for stations with missing sample volumes: an
  all-NA station no longer loses its description to a "no rows to
  aggregate" error, and missing counts/biovolume values are now spelled out
  as "not available" in the prompt instead of a literal "NA", which gave the
  model no signal that the value was missing.
- Fix a read-only or locked annotations database aborting the whole cruise
  load: read paths no longer run schema DDL and degrade gracefully (empty
  annotations / auto-generated class list, with a warning). All database
  connections now set a 5-second busy timeout so brief write locks from
  ClassiPyR wait instead of failing immediately.
- Fix a crash ("could not find function `build_cruise_info`") when excluding
  a sample in the installed app: the helper is now exported so
  `inst/app/server.R` can call it.
- Fix gallery selection state getting out of sync between the browser and the
  server. Previously the highlights could show images as deselected while
  they were still selected server-side (or vice versa), so a later relabel or
  store-annotations action could silently include images from an earlier
  selection. The server-side selection is now mirrored to the browser on
  every change and re-applied after each gallery re-render.

# algaware 0.2.0

## Minor improvements and fixes

- Describe chlorophyll in the generated report text according to the selected
  chlorophyll source: FerryBox and CTD values are "chlorophyll fluorescence",
  while LIMS bottle and hose (0-10 m integrated) values are "chlorophyll-a
  concentration" (measured on a filter). Previously the text always referred
  to fluorescence regardless of the source.
- Name the downloaded Word report `Algaware_<Report No>.docx` using the
  "Report No" entered in the Report tab, falling back to `Algaware_X.docx`
  when no number is entered.
- Abbreviate repeated species binomials across the whole Station reports
  section: a species written out in full at one station (e.g.
  *Nodularia spumigena*) is abbreviated (*N. spumigena*) at any later station,
  following standard biological convention.
- Also abbreviate repeated binomials within each summary (English and Swedish
  treated separately): a species spelled out in full in the West Coast part or
  the HAB sentence is abbreviated where it recurs in the Baltic part of the
  same summary.
- Order report sections consistently with West Coast before Baltic Sea
  throughout (heatmaps, relative-biovolume bars, station reports, image
  mosaics and the front-page mosaic overview), matching the order already
  used in the summary/abstract.
- Fix the generated Word report sometimes disappearing (failed download) when
  page numbering was post-processed. The report is no longer deleted before
  being rebuilt, and the rebuild uses the `zip` package instead of an external
  `zip` executable that may be missing on some servers.
- Stop Microsoft Word prompting to update fields ("This document contains
  fields that may refer to other files...") when opening the report, by
  clearing the dirty-field flags on the page-number field. Page numbers still
  update automatically.
- Fix station-visit aggregation silently dropping taxa whose biovolume or
  carbon value was missing (e.g. a failed or missing feature file). Such rows
  were discarded entirely, including their valid cell counts, which
  under-reported counts and skewed the per-litre concentrations and presence
  categories. Aggregation now tolerates `NA` measures per column.
- Fix a double-counting risk when re-joining `AphiaID` after aggregation: a
  taxon name mapping to more than one `AphiaID` could duplicate its rows and
  inflate biovolume in the report. The join now keeps a single `AphiaID` per
  taxon, preferring a non-missing value.
- Require `ggplot2` (>= 3.4.0) for the `linewidth` aesthetic used in CTD
  figures, and `tidyr` (>= 1.1.0) for `pivot_wider()`/`pivot_longer()`.
- Split llm.R, plots.R and report.R into manageable file sizes
- Migrate pie chart plotting from internal functions to `SHARK4R` 1.2.0
- Fix biomass and chlorophyll maps failing with "no rows to aggregate" when
  FerryBox provides no valid chlorophyll readings. The chlorophyll column is
  now omitted when entirely missing, and map aggregation tolerates all-`NA`
  chlorophyll.
- Allow downloading the corrections log at any time after making corrections,
  without first generating the Word report.
- Fix the validation gallery getting stuck in an infinite loop, switching back
  and forth between two classes, when the class navigation arrows were clicked
  while a whole-class relabel was still in progress. Selectize echo events can
  no longer feed back into the current class index.
- Add an "Unclassify Selected" button to the Validate tab: a one-click shortcut
  that moves the selected images to "unclassified" without picking a target in
  the Relabel Selected dropdown.
- Rename the "Invalidate Selected" and "Invalidate Class" buttons to "Unclassify
  Selected" and "Unclassify Class", and use the same wording in the validation
  status summary and import preview, so the label matches the resulting
  "unclassified" state.
- Fix stations with Swedish characters (e.g. `Å17`, `SLÄGGÖ`,
  `BY39 ÖLANDS SÖDRA UDDE`) silently dropping out on non-UTF-8 locales (such as
  Windows Server), which also removed whole sampling days from downloads, pie
  charts and the image-count cruise track. Every bundled/external text file is
  now read with its declared encoding (UTF-8 or latin1) and normalised to
  UTF-8, and station-name matching compares on UTF-8, so results no longer
  depend on the host machine's locale.

# algaware 0.1.0

First release.

## Shiny application

- Interactive Shiny app (`launch_app()`) for end-to-end IFCB cruise reporting.
- Sidebar workflow: Settings → Data → Validate → Report.
- Loading overlay with smooth fade-in on first render.

## Data loading

- Downloads IFCB samples from an IFCB Dashboard instance for a selected cruise
  or date range.
- Automatic spatial matching of IFCB samples to AlgAware monitoring stations
  using a configurable bin radius.
- Merges FerryBox chlorophyll fluorescence from a locally configured data
  folder.
- Processes HDF5 classification files together with feature files into 
  biovolumes and carbon estimates using iRfcb.
- SQLite annotation database (ClassiPyR-compatible schema) for exporting
  validated image annotations as training data.

## Validation

- Gallery tab for browsing IFCB images organised by class.
- Per-image and per-class relabelling (reassign to any class in the global
  class list or a custom class) and invalidation.
- Custom class creation with full scientific name, AphiaID, HAB flag, and
  italic formatting metadata.
- Corrections log importable in future sessions to replay relabellings
  automatically.

## Samples tab

- Table view of all samples with exclusion/re-inclusion controls.
- Excluded samples are removed from all summaries, maps, mosaics, and the
  report.

## Images (mosaic designer)

- Interactive mosaic builder for Baltic Sea and West Coast images.
- Binary-search layout algorithm to maximise image size within canvas bounds
  (rectpacker).
- Per-taxon image re-rolling and configurable image count per mosaic.

## Maps and plots

- Station maps: image count, phytoplankton group composition pie chart
  (Diatoms, Dinoflagellates, Cyanobacteria, Cryptophytes, Mesodinium spp.,
  Silicoflagellates, Other), and chlorophyll maps.
- Cyanobacteria pie slice colour: teal-cyan (`#14B8A6`).
- Image count map legend: "Images (counts/L)"; width matched to chlorophyll
  map so y-axes align in the Word report.
- Chlorophyll source selector: FerryBox, CTD fluorescence, LIMS bottle
  (0–20 m), or LIMS hose-integrated (0–10 m).
- Regional heatmaps and stacked bar charts for Baltic Sea and West Coast.
- Summary DT table with per-station taxa and biovolume data.

## CTD panel

- Fluorescence depth profiles per station from CNV files (`oce`).
- Regional Chl-a time-series with 1991–2020 climatological mean ± SD ribbon.
- Automatic station name synonym resolution via `station_mapper.txt`.

## Word report generation

- Generates a Word `.docx` report from an `officer` template with:
  - Front page with logo, diarienummer, phytoplankton group composition pie map, and report number.
  - Swedish summary (Sammanfattning) and English summary (Abstract).
  - Cruise metadata table.
  - Image mosaic overview with numbered captions and italic species formatting.
  - Image count map, chlorophyll map, heatmaps, and stacked bar charts.
  - Per-station sections with image mosaics.
  - CTD fluorescence profiles and Chl-a time-series.
- Species names are italicised in Word output; HAB taxa are marked with a red
  bold asterisk.

## LLM text generation

- Optional AI-generated report text via OpenAI (`OPENAI_API_KEY`) or Google
  Gemini (`GEMINI_API_KEY`).
- Generates Swedish summary, English summary, and individual station
  descriptions guided by a configurable writing guide
  (`inst/extdata/report_writing_guide.md`).
- HAB taxa are deterministically marked with `*` regardless of LLM output.
- Default OpenAI model: `gpt-5.1`. Override via `OPENAI_MODEL` environment
  variable.
- Retry on HTTP 429 (rate-limited) and 503 (service overload) with exponential
  back-off up to 120 s.
- Bloom alert instructions appended to prompts when conditions are met: spring
  bloom (West Coast, Jan–Feb, diatoms > 50 % biovolume at any station,
  chl > 3 µg/L) and cyanobacterial bloom (Baltic, Jun–Aug, cyanobacteria
  > 50 % biovolume at any station, chl > 3 µg/L).

## Taxa lookup and warning levels

- Bundled `taxa_lookup.csv` maps classifier class names to WoRMS scientific
  names, AphiaID, HAB flag, italic formatting, warning level abundance, and 
  sflag qualifiers.
- Custom classes can be added interactively in the app and are merged into
  the taxa lookup at report time.

## Configuration

- `inst/extdata/standard_stations.yaml` — standard CTD stations and regional
  groupings.
- `inst/extdata/station_mapper.txt` — raw station name synonyms for CNV/LIMS
  matching.
- `inst/extdata/annual_1991-2020_statistics_chl20m.txt` — Chl-a climatology
  for CTD time-series ribbon.
- `inst/extdata/report_writing_guide.md` — LLM system prompt / style guide.
- `inst/config/phyto_groups.yaml` — phytoplankton group definitions (class,
  phylum, genus mappings for WoRMS lookup). Edit to add or rename groups
  without touching R code. Read via the exported `assign_phyto_groups()`.
