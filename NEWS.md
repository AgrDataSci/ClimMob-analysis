ClimMob-analysis (development version)
=========================

### Changed

* New layout for the reliability chart, taken from the gosset vignette on gari and eba consumer testing. Each item is a point at its probability of being preferred over the check, with bars of one quasi standard error and a line at 0.5, where item and check are equally likely to win. Items are sorted by their reliability in the reference trait, and each trait has its own panel, with the reference trait first. The bars replace the old chart of "improvement" (reliability / 0.5 - 1), which hid the uncertainty. The report text now reads values against 0.5, in the six languages. `reliability-data.csv` keeps the same columns, sorted by trait and item.
* Sam Dumble (Stats4SD) is credited in the README and in the code of `multcompPL()` and `pl_anova()`. He wrote ClimmobReport, the first automated ClimMob report, in 2019, and both functions still follow his code.

ClimMob-analysis v4.1.0 (2026-11-19)
=========================

### New

* Shorter main report. The attrition table, the forms by data collector, the list of traits analysed and the favourability of every trait move to the appendix. The main body keeps the attrition chart and the favourability of the reference trait and yield only, so trials with many traits or enumerators stay readable. Maps are sized from the shape of the country instead of a fixed landscape frame. Tables get column widths from their content, so short numeric columns no longer take the room of text columns (Word squeezed the release summary before). One colour scheme for all charts, ColorBrewer BrBG for diverging scales, Greens for sequential and Paired for groups, through `pal_diverging()`, `pal_sequential()`, `pal_qualitative()` and `pal_one()` in `R/01_utils.R`. The report structure is documented in `docs/report-structure.md`.
* Feedback templates in `feedback/`. Print-ready participant sheets, an optional items page, a community flyer, a certificate of participation and a facilitator guide for feedback workshops, built from the `extra-outputs/ai-ready/` tables and a short `trial.json`. Text in English and Norwegian, one shared colour theme, Python and R renderers on the same `feedback.json` contract, and a protocol for AI assistants in `feedback/AGENTS.md`. Developed on the INNOFORAGE trials in Norway.
* Free-text answers read by Sikia Analytics. When ClimMob sends `SIKIA_results` with the data, the report gains a section "What participants said in their own words", with the topics mentioned and their sentiment, the same by item when Sikia linked mentions to items, one positive and one negative quote per top topic, and the topic tree. The summary of the report opens with what participants talked about most, with one quote, and the ranking section gains "Why they preferred it", the praise and complaints behind every item. Tables and charts go to `extra-outputs/sikia-*`. Texts in the six report languages. The simulated maize fixture now carries simulated Sikia results (`dev/simulate-sikia-results.py`), so CI renders the section.
* Maps are drawn in the Equal Earth projection (EPSG:8857), the equal-area world map endorsed by the UN General Assembly in September 2026 and the standard across the AgrDataSci AI-ready suite. Areas keep their true relative size. The projection is set once in `MAP_CRS` (`R/31_map_and_climate.R`); coordinates stay in WGS84 for every calculation.
* Participation map. The trial plots are drawn by whether the participant answered the latest data collection moment, so teams can plan visits and reminders (`participation-map.pdf`). It uses the boundaries already downloaded for the trial map and draws the points alone when they are not available.
* Value of more answers. The model of the reference trait is taken as the truth and trials with fewer and more participants are simulated from it. The report shows the expected accuracy of the ranking and the chance of finding the best item with the answers available now and if all registered participants answered (`data-value.pdf`, `data-value.csv`). The number of simulations is set with `data_value_nsim` (50 by default).
* Kendall tau between the reference trait and the other traits now has 95% intervals from a bootstrap of participants, in the chart, the appendix table and `kendall-tau.csv`. The number of resamples is set with `kendall_nboot` (200 by default, 0 to skip).
* New report texts in English, Spanish, French, Portuguese, Swahili and Norwegian. The Spanish, French, Portuguese and Swahili texts were machine-drafted and need review by the team.
* Climate in one chart. The climate section opens with the season numbers (median total rainfall with its 10th to 90th percentile, longest dry spell, day maximum and night minimum) and one figure with cumulative rainfall and day and night temperature along the season, as the median across plots with a percentile band, or one line per group when the request sets `climate_groups` to a column with a geographic meaning (region, agroecology), with the data collection moments marked in days from planting (`season_plot()`, `season-climate.pdf`). The weekly index panels move to the appendix with a new climate envelope chart, every plot by total rainfall and maximum day temperature (`climate_envelope_plot()`, `climate-envelope.pdf`).
* The tree on the map. After the Plackett-Luce tree, a figure shows the trial plots coloured by the node they fall in, next to the distribution of each numeric split variable with its threshold (`tree_nodes_plot()`, `tree_splits()`, `plackettluce-tree-nodes-map.pdf`, `plackettluce-tree-splits.csv`).
* Climate data for trials that span more than two degrees. NASA POWER serves regions of at most 5 x 5 degrees and climatrends pads its regions by two degrees, so wide trials failed with "Please provide correct bounding box values". `climate_by_region()` now splits the fields into groups of at most two degrees before calling `rainfall()` and `temperature()`. The simulated maize fixture spreads its fields across the maize areas of Kenya (`dev/simulate-trial-locations.py`), which exercises this.
* `get_monitoring()` returns the matrix of answers by participant and moment (`responses`), and `get_testing_sites_map()` returns the boundaries it downloaded (`adm`).
* The README has a citation block to copy, as plain text and BibTeX. `dev/release.R` keeps its version and year in step with `CITATION.cff`.

ClimMob-analysis v4.0.0 (2026-10-31)
=========================

### New

* Reports in English, Spanish, French, Portuguese, Swahili and Norwegian, following the `Languaje` field of the request (issue #62). All text is in `report/i18n/*.csv` so translators work in one file, and chart labels, table headings and dates follow the language. Swahili and Norwegian need review by native speakers.
* Trial monitoring section, available before any trait has enough answers: participation and attrition at every data collection moment, by group when requested (issue #79), answers by type for every trait, including dropped traits, and forms by data collector. A report requested early in the season shows the progress of the trial instead of an error.
* Summary at the start of the report and a section with the evidence for variety release: every item against the check, with the probability of beating it, the favourability score (issue #117), the traits where it is better or worse, and the yield relative to the check when measured.
* Analysis by group (`Split`) with balance checks (issue #55). Groups with fewer than 20 valid answers, or without a label, are not compared and the report says why and what the overall results then reflect. When groups are unbalanced a balanced ranking gives every group the same weight. Differences between groups are tested trait by trait, and agreement within and between groups is reported.
* Analysis of measured traits proposed by Hugo Dorado (issue #107). Zeros as missing plots, outliers by the IQR rule, means adjusted for the farm with a linear mixed model (lme4, or farm as fixed effect when it fails), comparison with the check and broad-sense heritability by the ad hoc method of Holland et al. (2003).
* The climate window follows the data collection moments of the project instead of a fixed 60 days, and the climate indices are tested as covariates in the Plackett-Luce trees (issue #105).
* New feedback for participants based on Schumann et al. (2024) and Müller et al. (2025). A one-page feedback sheet with the own ranking next to the ranking of everyone for the same three options, best and worst by trait, a note on release and optional recommendations and contact. A separate certificate of participation. A one-page community result for meetings and for participants who did not answer. PDF for printing, PNG for phones, and the Word file per participant as before.
* AI-ready tables of the results and a guide for writing feedback with an AI assistant, in `extra-outputs/ai-ready/`.
* Local analysis without a ClimMob request. `build_pars_from_cmlist()` builds the parameters from the project, and `suggest_harmonization()`, `combine_projects()` and `pars_from_harmonization()` combine projects built from different templates. See `run-local/` and `docs/combine-projects.md`.
* `AGENTS.md`, `CLAUDE.md` and `llms.txt` for AI agents, and `docs/outputs.md` describing every output.
* Continuous integration that runs the whole workflow on a simulated project (issue #35), and `dev/release.R` with a release workflow.
* `ggchicklet` is no longer needed. It was not on CRAN and only drew rounded bars in the Kendall chart, which now uses standard bars.

* The licence changes from CC BY-SA 4.0 to MIT, which suits code and lets others reuse any part of the workflow with attribution. Hugo Dorado-Betancourt joins the authors. The README and `CITATION.cff` use the permanent Zenodo DOI 10.5281/zenodo.3976631.

### Structure

* The code is reorganised in `R/` by responsibility, replacing `modules/`. `ClimMob.R` is now a short entry point and the call from the server is unchanged.
* `run_step()` replaces the repeated `tryCatch()` blocks. Each step is logged with its status, time, warnings and the R calls that led to an error. Steps that depend on a failed step are skipped.
* The Plackett-Luce outputs (log-worth, worth map, ANOVA, net winning, reliability, Kendall tau) are separate steps, so one failure does not remove the others from the report.
* Trial coordinates are a separate step, so a failed map download no longer stops the agroclimatic analysis.
* Reports are rendered in a temporary copy of `report/`, with an explicit list of objects. Two reports can render at the same time on the server.
* If the main report fails to render, a short report with the errors is written under the same file name, so ClimMob always receives a report.
* Optional debug folder (`CLIMMOB_DEBUG_DIR`) with the inputs, all results and a reproducible function for each failed step.
* `run-local/` calls `run_climmob_analysis()` directly, replacing `source2()` and line numbers.
* Unit tests in `tests/`.
* Unused functions and old templates are removed.

### Bug fixes

* Plackett-Luce trees dropped every covariate when none had near zero variance (`Gdata[, -integer(0)]`), so trees could rarely be produced.
* Writing the agroclimatic CSVs used list names that did not exist and stopped the script before the outlier table was written.
* `force_pseudo_rank()` assigned a transposed matrix, scrambling the pseudo rankings. It now also uses a fixed seed so the same data gives the same report.
* The cap of eight groups was never applied (`isTRUE()` on a vector).
* Covariate type checks failed on objects with two classes, such as dates.
* Highly correlated covariates were both removed. One of each pair is now kept, and the check runs on numeric covariates as intended.
* Covariates with any missing descriptive field (for example `questionAsked`) were silently dropped.
* Covariate names with special characters broke the tree formula.
* `organize_quantitative_data()` read the global `cmdatajson` instead of its argument, and failed when no enumerator column existed.
* The cleaned ranking data was discarded. All steps now use the cleaned data.
* A trait whose columns could not be found stopped the whole analysis. It is now dropped with a message.
* An empty `Reference` gave no check item and broke the reliability section. The first item is used, as documented in v1.1.
* `reliability-data.csv` only had the last check. It now has all checks with a `check` column.
* A failed log-worth plot for the last trait stopped the whole Plackett-Luce step (subscript out of bounds).
* Projects without GPS no longer show a map error in the report appendix.
* Participant reports used the English "Not replied" label in all languages, and row numbers to find their text.
* `paste3()` added double spaces around the conjunction.
* The favourability table (`netwinning-data.csv`) left out the net winning score itself.
* Trait names were numbered ("Yield 2") even when the data collection moment already told them apart.

### Known behaviour kept on purpose

* Partial ties are removed from the rankings, as before.
* The table of items by group is switched off, as before.


ClimMob-analysis v2.0 (2025-12-25)
=========================

### Improvements 

- Uses geodata to generate trial maps avoiding issues in importing maps from leaflet
- Updates the introduction text
- Introduces the table with probability of winning


ClimMob-analysis v3.0 (2024-01-25)
=========================

### Improvements 

* Adds analysis of variance for variety performance
* Adds pseudo ranking when network is poorly connected

### Bug fixes 

* Fixes changes in reference for the log-worth plot




ClimMob-analysis v2.1 (2022-12-15)
=========================

### Improvements

* Enables participant individual reports
* Fix small issues in the text in main report 

ClimMob-analysis v2 (2022-06-22)
=========================

### Improvements

* Implement modules of data handling and analysis to allow the generation of different reports
* Add a simple forward selection to choose the best covariates for the Plackett-Luce trees
* Optimize the main script to avoid mistakes in placing tables and indices
* Update the participant reports, now the report in rendered as one single file (two per participant) and uses new display items i) a vertical bar plot to illustrate a podium ii) a horizontal bar plot with the probabilities of winning for the varieties in the baseline trait


ClimMob-analysis v1.2 (2021-03-17)
=========================

### Improvements

* New criteria in filtering the trait entries (participants' responses): (1) having at least 5 valid entries (no NA's, both positive and negative answered), and (2) that all the technologies are tested at least twice per given trait. 
* If no trait passes these criteria, then a report with the message is generated.
* The main script is revised in its structure and documentation to increase readability and improve bug fixes. The new structure to organise the sections follows, first an overview of the ClimMob project. Then the analysis of the main trait, followed by the other traits independently. Sections are now organised by trait and not but the type of analysis.
* The main trait (reference trait) is selected based on the availability of the most common reference traits, first the algorithm looks for the overall performance (or overall preference), then yield, then taste. If none of these traits are found, the algorithm selects the last trait assessed in the project, as provided by the arguments in the file `data.json`.
* The algorithm deals trait/covariates assessed more than once if in different data collection moments. To avoid issues in factor levels, we add an additional string with sequential numbers per each duplicated trait/covariate. Check function `rename_duplicates()` [here](https://github.com/agrobioinfoservices/ClimMob-analysis/blob/41cbb89934407480272318b8b09fe28e3ab7e0a9/R/functions.R#L764).
* We added a new chart showing the number of valid answers received for each trait in the data collection moments. Even those removed for the analysis due to few data available.
* Table with number of technologies assessed by gender now is produced based on the aliases of the variable "REG_gender" which makes possible the inclusion of new aliases.
* Information on the data collection moment is provided and linked to their respective traits and covariates. This will help the reader to find out which trait/covariate belongs to the data collection moment, mostly when the trait/covariate is collected in more than one data collection moment.
* An alpha of 0.5 is used in the Plackett-Luce tree for the main trait. This is to enable the creation of trees even with a small sample size. The algorithm still prints the message if the tree has significant groups with an alpha of 0.1 (default for the analysis).
* Minor improvements in sorting the traits for the participants' reports and how traits and question asked are displayed.
* Analysis will handle ties (if any)

### BUG FIXES

* Indices and p.values were mistakenly printed in the text describing the table of "Summary of differences found in varieties by trait" saying, for example, that one trait had significant difference when it did not. The indices in the data.frame are taken correctly now. This error did not influences the readability of previous versions of the mentioned table, only the text that is printed before it. 



ClimMob-analysis v1.1-2 (2020-12-13)
=========================

### Improvements 

* Enable the production of reports when registration and data collection are performed at the same time (*e.g.* market tasting)
* Variables from multichoice questions in ODK survey are now decoded and displayed as factors.

### Changes in behaviour

* The native characteristic 'overall characteristic' from the ClimMob default library is not required. If not provided the algorithm will use the last characteristic submitted in the file with the parameters for analysis (info.json). The reported is adapted to accept this new behaviour.
* In the case of error in matching the strings of covariates from the parameters (data.json) and data (info.json) the algorithm will not break but rather impute the "intercept" covariate.
* The file "climmob.R" executes all the code required to produce the reports. It calls for the other files in "R/" when needed.
* The reference to the [Tricot user guide](https://hdl.handle.net/10568/109942) is added to the report.

### Bug fixes

* Fixes an issue in matching the names of explanatory variables by using the string `$` to indicate the end of the pattern. 


ClimMob-analysis v1.1-1 (2020-08-14)
=========================

### Improvements
* More informative error messages
* Enable the production of participants individual reports
* Many bug fixes

### Changes in behaviour
* Name the report without project 'code'. The convention is `paste0("climmob_main_report", ".", extension)`

ClimMob-analysis v1.1 (2020-08-08)
=========================

### Improvements
* Analitical process was moved to a single script "R/analysis_climmob.R"
* Dynamic statements for the report based on the in-putted data and results from analysis. This will also make less complicated to translate the report to other languages
* Code is wrapped in a `tryCatch()` to prevent crashes when a non-expected behaviour in the data occurs. When any error occurs during the analysis the script will return a "failed report" with a message asking the user to contact ClimMob supporting service.
* The process now produce the reports for projects with only one characteristic, the 'overall_performance', which is mandatory. If overall_performance is missing the script will return the "failed report".
* Rankings can be build with more than 3 items per participant using `do.call()`, which will build the rankings with `rank_tricot()` when 3 items or with `rank_numeric()` when 4+ items. Projects with 4 or more items (to be tested by each participant) can now be enabled in ClimMob.net

### Changes in behaviour
* New argument (arg[10]) is added for the reference item (from a discussion with IITA and Cornell). The argument can be `NULL` or `NA` (which will take the first item as reference) or a character string selected by the user which should match with one of the items tested in the project.
* Map is build with package `leaflet`
* New packages added `leaflet` and `multcompView`
* Coordinates in the report map (if any) are clustered in groups with a resolution of 0.05, to comply with the participant's privacy. 


ClimMob-analysis v0.9 (2020-06-04)
=========================
### Improvents
* New function to plot Plackett-Luce trees

### Changes in behaviour
* New R packages added "patchwork", "ggparty", "ggrepel"]
* New bib file for the main report


ClimMob-analysis v0.8 (2020-04-29)
=========================

### Improvements
* Add map with trial plots when lonlat is available.
* Add number of valid answers in each characteristic in the first table of Section 1.
* Remove legend of self-explained figures.
* Add Partial Least Squares biplot.
* Some analysis are still performed in the .Rmd file as written by Stats4Dev. I've started a migration to the 'R/analysis_climmob.R' file for clarity and to make easy future debugs.
* Setup covariates before PLT analysis. Round floating numbers to 3 decimals (eg. lonlat). And coerce characters into factors.
* Fix colunms with p.values and harmonize all related tables

### Changes in behaviour
* Packages 'mapview' and 'ggrepel' are added

### Bug fixes
* Fix index of Table 1
* Fix palette smoothig in Fig 3.2 (and the others related to other characteristics) to accept more than 9 items.


ClimMob-analysis v0.7 (2020-04-15)
=========================

### Improvements

* Add conditional checks when only 'overall characteristic' is available to produce the report  



ClimMob-analysis v0.6 (2020-03-19)
=========================

### Improvements

* Add a script to check for packages updates **R/check_packages.R**. 
* Figures uses new implementations of 'gosset' to abbreviate large item names. 
* Figures now has better resolution with `dpi` argument. The default value is set to dpi=200, but can be adjusted in the main script **ClimMob.R**.
* Text revision, and checks for figure and tables titles for consistency.
* Use numbers for references to make a cleaner document and improve readability.


ClimMob-analysis v0.5 (2020-03-12)
=========================

### Fixed issues

* Very small sample size in minsplit for `pltree()` particulary in 'toy' demonstration of package automation
* Table of gender disaggregation now works when only one gender are find accross the data


### Improvements

* Figure with items network is added
* References to R packages used for report production are added
* Figure labels are added bellow the figures instead of Figure titles

ClimMob-analysis v0.4 (2020-02-21)
=========================

First release of new report