library(dplyr)
library(DatabaseConnector)
library (readr)


conn <- connect(connectionDetails)

#get table with source to concept mapping with synonyms of target concept
#to parameterise in a futuure


sql<-read_file("sql/get_mapping.sql")

DatabaseConnector::executeSql(connection = conn,sql)

mapping <-
  DatabaseConnector::renderTranslateQuerySql(connection = conn,
                                             "select s.*, case when c.concept_id is not null then 1 else null end as if_concept_name from scratch.scratch_ddymshyt.i_chap_map_no_eq s
left join vocabulary.v20250827.concept c on target_concept_id = c.concept_id and target_concept_name = c.concept_name
order by s.concept_code, if_concept_name desc, target_concept_name"  ) #concept name should go before synonym name, as search will start from it

#filter by the chapter
mapping01 <- mapping %>%
  filter(grepl("^(G|H)", concept_code))

mapping02 <- mapping01



#review all the codes of a given chapter
# mapping02 <- head (mapping01, 200) %>%
#   filter(
#     str_detect(orig_source_name, regex("\\s*or\\s", ignore_case = TRUE)))


# #get random codes
# set.seed(42)
#
# codes_200 <- mapping01 %>%
#   distinct(concept_code) %>%
#   slice_sample(n = 200)
#
# mapping02 <- mapping01 %>%
#   semi_join(codes_200, by = "concept_code") %>%
#   arrange(concept_code, desc(if_concept_name))

#codes <- c(
#  "F51.09",
#  "F52.8",
#  "F60.8",
#  "F60.89"
#)



#mapping02 <- mapping %>%  filter(concept_code =="I83.813")

#mapping02 <- tail (mapping,200)

#mapping02 <- mapping %>%  filter(concept_code %in% codes)
