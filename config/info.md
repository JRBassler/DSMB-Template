## How to use this app

**Report views.** Choose a view in the sidebar.

- **Open report**: data pooled across study groups, for the open session of the DSMB meeting. It never contains treatment assignment.
- **Closed report (coded groups)**: results by study group, with groups labelled by code (for example, Group A and Group B).
- **Closed report (unblinded)**: results by study group, with the real group names.

The closed views appear only when the randomization key is in the data version's `closed/` folder. Open and closed reports, and the coded closed view, follow the structure described by [Neaton et al. (2018)](https://journals.sagepub.com/doi/10.1177/1740774518764449). The unblinded view is offered because some DSMBs prefer to review unmasked results ([Meinert, 1998](https://www.nejm.org/doi/full/10.1056/NEJM199805073381911)).

**Tabs.** Each tab is one section of the report. The menus at the top group the tabs by section.

**Downloads.** Reports are built in the **Report** tab (top right, or "Build a report" on the left), for the view you have chosen. *Full report* starts with the sections that belong in the report ticked; untick any, or tick others to add them. *Report Draft* starts with nothing ticked: tick the tabs (and, if you like, the individual tables and figures) the team should check, and write why. A Report Draft is marked DRAFT FOR INTERNAL REVIEW on every page and opens with a summary of the comments. Each download is a .zip holding the Word report, a session information file, the package versions (`renv.lock`) needed to reproduce it, and the selection and comments as a file you can load back into the Report tab for the next round of review.

**Written text.** Comments, summaries, and other written text come from `reports/<version>/open.yml` (open report) and `reports/<version>/closed/closed.yml` (closed report). Edit those files, then restart the app. If a report has no text yet, the app uses the previous report's text and says so on screen. Grey dashed boxes appear on screen only and are not included in the downloaded report.

**Messages.** A grey box means there is not enough data yet. An orange box means something needs to be fixed, and says what. A red box means a section could not be prepared; the other sections are not affected.

## Changing the app

- **The data version used**: `REPORT_DATA_VERSION` in `R/settings.R`.
- **Small-cell rule, outlier method, and other settings**: `R/settings.R`.
- **Study details, milestones, and data versions**: `config/study_config.yml`.
- **Adding or removing a section**: `modules/module_list.csv` (set `enabled` to Y or N). To write a new section, copy `modules/_template.R`.
- **Using your own data**: see `docs/USING_YOUR_OWN_DATA.md`.
- **This page**: edit `config/info.md`.

## Disclaimers

- This app is a template. Every table, figure, and listing must be checked by the study statistician before the report is sent to the DSMB.
- The example data are simulated and describe no real participants or study.
- The app has not been validated for regulatory submissions.
- Closed-report content must never be shared with study investigators, site staff, or the sponsor's study team.

## References

- Neaton JD, Grund B, Wentworth D. [How to construct an optimal interim report: What the data monitoring committee does and doesn't need to know](https://journals.sagepub.com/doi/10.1177/1740774518764449). Clin Trials. 2018 Aug;15(4):359-365. doi: 10.1177/1740774518764449. Epub 2018 Mar 18. PMID: 29552920.
- Meinert CL. [Masked monitoring in clinical trials--blind stupidity?](https://www.nejm.org/doi/full/10.1056/NEJM199805073381911) N Engl J Med. 1998 May 7;338(19):1381-2. doi: 10.1056/NEJM199805073381911. PMID: 9571262.
