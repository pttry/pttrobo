# pttrobo 0.1.23

* `ptt_data_tosi()` can request dimension codes with `labels = FALSE` or
  `domain_mode = "codes"`, independently of language and column names. Coded
  robo helpers now preserve the requested language.

# pttrobo 0.1.22

* Export `ptt_data_tosi()` with identifier column names by default, sharing PTT
  conversion with the existing robo-named helpers. Results include canonical
  `tosi_id` metadata; legacy label/code defaults and raw-name YAML retrievals
  are unchanged.

# pttrobo 0.1.0

* Added a `NEWS.md` file to track changes to the package.
