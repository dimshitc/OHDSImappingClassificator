1) run get_mapping.sql # to do: remove name cleaning part, as it's done by LLM
2) run get_mapping_df.R # to add the sql call to this R script, currently it's set to get random 200 source concepts
3) run normalize_source_names.R to get cleaned up names
4) run clear_run.R to get final files # to do:
- make prompt shorter to to remove all these exclusions criteria as they handled by previous step,
- add number of row processed
investigate the "Inc" output file
- deal with "without" target concepts
