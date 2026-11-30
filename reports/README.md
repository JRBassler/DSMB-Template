# Report text (narratives)

Each DSMB report combines numbers the app calculates with text the study team
writes. The text for each data version lives here, in one folder per report:

```
reports/
├── _template/            # blank starting point for a trial's first report
│   ├── open.yml          #   text for the OPEN report
│   └── closed/
│       └── closed.yml    #   text for the CLOSED report (unblinded; keep separate)
├── sim_M03/              # example text for the simulated trial's reports
├── sim_M12/
├── sim_M18/
└── sim_FINAL/
```

- Each data version in `config/study_config.yml` names its folder (`narrative:`).
- **Carried forward:** a new report starts as a copy of the previous report's
  text (or of `_template/` for the first report), so you only edit what changed.
  The app will make this copy for you; by hand, copy the previous folder.
- **Open and closed text are kept apart.** `closed/closed.yml` may discuss
  results by arm, so it sits in its own `closed/` folder, like the randomization
  key, and is only used for the closed report.
- Text is plain YAML: keep the keys, write under them. A `|` after a key starts
  a block of text that can run over several lines.
- Like trial data, a real trial's report text should not be committed to a
  public repository; `.gitignore` shares only `_template/` and the `sim_`
  examples.
