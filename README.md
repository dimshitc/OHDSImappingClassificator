
1) run get_mapping_df.R # to add the sql call to this R script, currently it's set to get random 200 source concepts
2) run normalize_source_names.R to get cleaned up names
4) run run_LLM.R to get final files # to do:

- add number of row processed
investigate the "Inc" output file - probably Ok just for a manual review
- deal with "without" target concepts: for example, if source concept has "without", first compare the original name

- if 
