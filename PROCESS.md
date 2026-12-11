# Faculty Evaluation Report Process

Each faculty member receives a periodic evaluation report. Two different kinds
of feedback appear in that report, and they are handled very differently —
this document describes both, then the mechanics of how a report is produced
and sent.

**Repository:** https://github.com/fbuckhold3/imslu_faculty_dashboard

The report pipeline lives in [`reports/`](reports/) and
[`data-refresh/`](data-refresh/). (The interactive Shiny app in this repo is
dormant and not part of this workflow — see [`CLAUDE.md`](CLAUDE.md).)

---

## 1. Resident feedback *about* the faculty member — anonymous

This is what residents say about the faculty member: numeric teaching ratings
and free-text "plus / delta" comments. It is always **anonymous** — no
resident is ever named, and the report is built so that feedback cannot be
traced back to an individual resident:

- Free-text comments are shown in **randomised order with no attribution** —
  no name, no date, no rotation — so a comment cannot be matched to the one
  resident a faculty member worked with at a given time.
- Only **aggregate** numeric scores (means / domain averages) are shown, never
  a per-resident row.

**A report is generated only once enough new feedback has accumulated — at
least 5 new evaluations since that faculty member's last report.** The window
is *not* a fixed calendar period. Evaluations accumulate across months or years
until the threshold is reached, so a faculty member who is evaluated only
occasionally still eventually receives a substantive report rather than a
perpetually sparse one.

- Accumulation is tracked per faculty in `state/report_log.csv` (`record_id`,
  last report date, the date reported through, and the count sent). Each run
  counts only evaluations dated **after** that faculty member's last report.
  A faculty member who has never been reported counts against all of their
  dated evaluations to date (the first-report bootstrap).
- **Below 5 new evaluations**, the faculty member is **held** — no report is
  rendered, nothing is added to the email manifest, and the log is not stamped,
  so their evaluations carry forward to the next run.
- **At 5 or more**, the report is generated covering that window, the email is
  sent, and the log is stamped with the run date.

Within a generated report, two further minimums gate what is shown:

- **Numeric ratings** display at **≥ 5 evaluations** in the window
  (`MIN_EVALUATIONS <- 5`, in `R/utils/calculations.R`).
- **Free-text comments** display at **≥ 5 comments** in the window
  (`MIN_COMMENTS <- 5`, in `reports/faculty_report.qmd`).

These minimums are what guarantee anonymity: when only one or two residents
have contributed, nothing is displayed, so no faculty member can infer who said
what. Accumulating over a longer window only strengthens this — more residents
and more mixing, never fewer.

---

## 2. The faculty member's feedback *to* residents — names de-identified

The report also summarizes the feedback the faculty member **gave to
residents** (their resident assessments), presented as an AI-generated
narrative of their teaching and feedback patterns.

- **Resident names are de-identified** before any of this text is processed or
  shown. `attendfeedback::run_deidentification()` strips resident names from
  the corpus — using a fresh resident roster on every run, nickname-variant
  expansion, and redaction of pooled/rotator records — so the summary never
  reveals which resident received which comment.
- This narrative appears only for faculty with **≥ 10** resident evaluations on
  record (`attendfeedback::SYNTH_MIN_EVALUATIONS`); below that the report shows
  an explanatory notice instead.

---

## How a report is produced and sent

Three manual steps, roughly twice a year:

1. **De-identify + synthesize** — `data-refresh/refresh_feedback_data.R` pulls
   the faculty assessments for the period, de-identifies them (section 2), and
   writes the per-faculty AI synthesis to `data/synthesis_cache.rds`.
2. **Render + stage** — `reports/send_faculty_reports.R` pulls the faculty
   roster and rating data fresh from REDCap. For each faculty member it reads
   `state/report_log.csv`, counts the evaluations received since their last
   report, and **holds** anyone below the 5-evaluation threshold (section 1);
   the rest are rendered and their log entry is stamped with the run date. It
   renders the Quarto templates to HTML (individual, division, fellowship, and
   the leadership/PD dashboard), writes everything plus `manifest.csv` /
   `manifest.xlsx` to a dated run folder, and prints a held-vs-sent summary.
   Run it with `TEST_MODE <- TRUE` first for a dry run that reports the
   hold/send decisions without rendering or touching the log.
3. **Distribute** — the run folder is uploaded to OneDrive by hand, then a
   **Power Automate** flow is triggered. Power Automate reads the `Manifest`
   table in `manifest.xlsx`, routes each file to the right recipient, **sends
   the emails**, and archives the files. Nothing in this repo sends email — mail
   goes out only when that flow is triggered. The leadership/PD dashboard is
   deliberately left out of the manifest and sent manually.

There is no real-time send: faculty receive a report only when steps 2 and 3
are run, and only once they have accumulated at least 5 new evaluations since
their last report (section 1). The accumulation gate applies to **individual**
faculty/fellow reports only — the division and fellowship summaries are
generated every run, and the leadership/PD dashboard is produced every run and
sent manually.
