# parlcat2Rep (development version)

* New revision of the corpus (`corpus5.4`), with corrected text and segmentation:
  33,329 speeches and 3,919,226 words. Turns that were inside the speech of
  another person are now separate, so `ordre` and some speakers change. The
  annexes of the *Diari* are no longer part of the speeches. Run
  `parl_download()` again to get the new text.
* The 864 documents read or printed during the sessions are separate rows
  (`resolucio == "document"`), without person or party. `parl_speeches()` drops
  them by default (`spoken_only = TRUE`), and `parl_sessions()` and
  `parl_metadata()` count them in `n_documents`.
* `parl_metadata()` reports the text revision (`text_revision`).
* First working version, for dataset *Voices of the Republic* v1.0.
* Speech metadata and reference tables bundled with the package; the text of
  the speeches (about 6 MB) is downloaded once with `parl_download()`.
* Filtering by year, dates, person, party on the date, session, office and
  government/opposition (`parl_speeches()`).
* Text search, keyword in context and trends (`parl_search()`, `parl_kwic()`,
  `parl_trend()`, `parl_plot_trend()`), and conversion to 'quanteda' and
  'tidytext'.
