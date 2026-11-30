# =============================================================================
# settings.R - report-wide settings for the DSMB template
#
# Change a value here and every module that uses it follows. Study facts
# (dates, schedules, files) live in config/study_config.yml instead.
# Settings marked "default" can also be changed in the app, in the Display
# options panel on the right of the tab concerned; reports built in the Report
# tab use the values on screen, and session_info.txt records them.
# =============================================================================

### Data version used for the report ####
# The data version (an id from data_versions: in config/study_config.yml) that the app
# and the downloaded report use. Earlier versions listed there are used only to mark
# what is new since the last report. Leave "" to use the last version listed.
REPORT_DATA_VERSION <- "FINAL"   # %USER:SET% id of the data version this report covers

### Small cells ####
# In the OPEN report, counts from 1 to MIN_CELL_SIZE - 1 are shown as "<5" where
# participants are broken down by site or by reason (e.g. reasons for leaving
# the study), to reduce the risk of identifying individuals. Overall totals are
# always shown, and the CLOSED report shows exact counts.
MIN_CELL_SIZE <- 5   # %USER:CHECK% match your DSMB charter's small-cell rule

### Open report grouping ####
# The open report never shows results by arm. Its tables are shown overall and,
# where useful, by this ADSL column (site by default). Set to "" for overall only.
OPEN_GROUP_BY <- "SITEID"   # %USER:CHECK% column the open report is broken down by ("" for none)

### Outcomes (Primary, Secondary and Exploratory outcomes tabs) ####
# Every outcome is shown for all participants. These add breakdowns; each can
# also be switched on or off in the Display options panel of the outcome tabs
# (these are the defaults).
OUTCOME_BY_SITE  <- FALSE   # %USER:OPTION% also show each outcome by site
OUTCOME_BY_GROUP <- TRUE    # %USER:OPTION% closed report only: also show by study group

# p-values for differences between sites or groups: log-rank (time to event),
# t-test or one-way linear model (continuous), Pearson chi-square or
# Cochran-Mantel-Haenszel (categorical). Off by default.
# Shown inside the tables already there: in the comparison table (closed
# report, by study group) or as a p-value column of the summary table.
# Exploratory outcomes never get p-values.
SHOW_P_VALUES    <- FALSE   # %USER:CHECK% show p-values only if your charter or SAP calls for them

# Time-to-event curve: "km" (Kaplan-Meier, percentage still event-free) or
# "cif" (cumulative incidence, rising from 0). Rising curves are often easier
# to read when events are uncommon (Pocock, Clayton & Altman, 2002). Every
# plot of a time-to-event outcome follows this, as does the Word download.
TTE_CURVE        <- "km"   # %USER:OPTION% "km" or "cif"

# Test for ordered categorical outcomes (TYPE = ordinal): "cmh" (Cochran-
# Mantel-Haenszel mean score statistic, which uses the order) or "chisq"
# (Pearson chi-square, which ignores it).
ORDINAL_TEST     <- "cmh"   # %USER:CHECK% the test named in your SAP: "cmh" or "chisq"

### Baseline tab ####
# Defaults for the Baseline tab's Display options panel.
BASELINE_BY_SITE <- TRUE     # %USER:OPTION% also show the table by site
BASELINE_NUMERIC <- "both"   # %USER:OPTION% numbers: "both", "mean" (mean (SD)), or "median" (median (Q1, Q3))
BASELINE_RANGE   <- TRUE     # %USER:OPTION% also show min to max for numbers
BASELINE_MISSING <- TRUE     # %USER:OPTION% show a Missing row when values are missing

### Enrollment tab ####
# The projected date for reaching the enrollment target assumes enrollment
# continues at the pace of the last ENROLL_RATE_DAYS days.
ENROLL_RATE_DAYS <- 90   # %USER:OPTION% days of recent enrollment used to project the end date

### Outlier check ####
# Used by R/outliers.R, the Outlier review tab, and tools/find_outliers.R.
# Values are only FLAGGED for review;
# the template never changes, removes, or imputes data.
#
# OUTLIER_METHOD: which rule flags a value as a potential outlier.
#   "modz"   Modified z-score (Iglewicz & Hoaglin, 1993; also recommended by
#            the NIST/SEMATECH e-Handbook, section 1.3.5.17). DEFAULT.
#            M = 0.6745 * (x - median) / MAD, flagged when |M| > cutoff.
#            Robust: the median and MAD are not pulled by the outliers
#            themselves (Leys et al., 2013).
#   "tukey"  Tukey's fences (Tukey, 1977): flagged when x < Q1 - k*IQR or
#            x > Q3 + k*IQR. The rule behind the standard boxplot.
#   "adjbox" Adjusted boxplot for skewed data (Hubert & Vandervieren, 2008):
#            Tukey's fences widened on the long side using the medcouple.
#            Needs the 'robustbase' package.
# Right-skewed variables (many lab values) can be checked on the log scale:
# set OUTLIER_SCALE = LOG for that parameter in config/endpoint_dictionary.csv.
OUTLIER_METHOD <- "modz"   # %USER:CHECK% the rule in your data management plan: "modz", "tukey" or "adjbox"

# Cutoff for each method (the one matching OUTLIER_METHOD is used).
#   modz:   |M| > 3.5 is the published recommendation (Iglewicz & Hoaglin).
#   tukey:  k = 1.5 ("outside"); 3 gives "far out" values only.
#   adjbox: k = 1.5, as in Hubert & Vandervieren.
OUTLIER_CUTOFF <- c(modz = 3.5, tukey = 1.5, adjbox = 1.5)   # %USER:CHECK% cutoff for each method

# Values are compared within these groups (each parameter at each visit), with
# all arms pooled, so the check itself never uses treatment assignment.
OUTLIER_GROUP_BY <- c("PARAMCD", "AVISITN")

# Groups with fewer non-missing values than this are not checked; the tab says
# "not enough data" instead.
OUTLIER_MIN_N <- 10   # %USER:OPTION% smallest group that is checked

# Outlier review tab: what it shows first (each can be changed in the app's
# Display options panel; the method and cutoff above are its defaults).
OUTLIER_VARIABLE   <- "all"          # %USER:OPTION% "all", or one variable (e.g. "BMIBL", "SYSBP")
OUTLIER_SCALE_MODE <- "dictionary"   # %USER:OPTION% "dictionary" (OUTLIER_SCALE per parameter), "linear", or "log"

### App ####
# Modules switched on in modules/module_list.csv whose file does not exist yet
# are shown as "planned" tabs while TRUE (useful while adding a module); set
# FALSE to hide them.
SHOW_PLANNED_MODULES <- TRUE   # %USER:CHECK% set FALSE before sharing the app

# Size of figures in the downloaded Word report, in inches (page width 6.5).
REPORT_FIG_WIDTH  <- 6.5   # %USER:OPTION% figure width in the Word report (inches)
REPORT_FIG_HEIGHT <- 4   # %USER:OPTION% figure height in the Word report (inches)

# Page breaks in the downloaded Word report:
#   "section"  each tab (numbered 3.1, 3.2, ...) starts on a new page
#   "item"     as "section", and every table and figure also starts on a new page
#   "none"     sections and items follow on without breaks
# Wide tables always sit on their own landscape pages.
REPORT_PAGE_BREAKS <- "section"   # %USER:OPTION% "section", "item" or "none"
