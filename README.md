
1) run get_mapping_df.R # to add the sql call to this R script, currently it's set to get random 200 source concepts
2) run normalize_source_names.R to get cleaned up names
4) run LLM_run_test.R to get final files # to do:

- add number of row processed

- deal with "without" target concepts: for example, if source concept has "without", first compare the original name

