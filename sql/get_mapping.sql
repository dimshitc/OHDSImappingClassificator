use vocabulary.v20250827;

--I chapter
create table scratch.scratch_ddymshyt.f_chap_mapped as 
with
map_to_cncp as ( select * from (
select c.concept_id, c.concept_class_id, c.concept_code, c.concept_name, c2.concept_id as target_concept_id, c2.concept_code as target_concept_code, c2.concept_name as target_concept_name ,
count(1) over (partition by c.concept_id) as cnt 
from concept c
join concept_relationship cr on c.concept_id= cr.concept_id_1 and cr.relationship_id ='Maps to'
join concept c2 on cr.concept_id_2 = c2.concept_Id
where c.vocabulary_id ='ICD10CM' and c.concept_code like 'F%'
) a where cnt =1)
,
orig_map as (
select * from map_to_cncp
union 
select distinct c.concept_id,c.concept_class_id, c.concept_code, c.concept_name, c2.concept_id as target_concept_id, c2.concept_code as target_concept_code, replace (replace (s.concept_synonym_name,' (disorder)', ''), '(finding)', '') as target_concept_name
, 1 as cnt from concept c
join concept_relationship cr on c.concept_id= cr.concept_id_1 and cr.relationship_id ='Maps to'
join concept c2 on cr.concept_id_2 = c2.concept_Id
join concept_synonym s on s.concept_id = c2.concept_Id and s.language_concept_id = 4180186
where c.vocabulary_id ='ICD10CM' and c.concept_code like 'F%'
and c.concept_id in (select concept_id from map_to_cncp)
order by concept_code
)
select concept_id,concept_class_id, concept_code, concept_name as orig_source_name, 
case when not concept_name rlike '(?i)(both|combined|Hypertensive heart and chronic kidney)' then
replace (replace (regexp_replace ( 
concept_name, 
', not otherwise specified|, other type|Unspecified |, unspecified|, unspecified severity|, uncomplicated|Other | other|Specific |, unspecified site| of other and unspecified parts|Other specified |, not elsewhere classified|Other and unspecified |Other forms of |Other type of |Nonspecific | of other sites',
'', 'gi'), ' and ', ' or '), 'disorders', 'disorder') 
else 
replace (regexp_replace ( 
concept_name, 
', not otherwise specified|, other type|Unspecified |, unspecified|, unspecified severity|, uncomplicated|Other | other|Specific |, unspecified site| of other and unspecified parts|Other specified |, not elsewhere classified|Other and unspecified |Other forms of |Other type of |Nonspecific ',
'', 'gi'), 'disorders', 'disorder') end as concept_name, -- other rules
--replace (regexp_replace (concept_name, ', not otherwise specified|, other type|Unspecified |, unspecified|, unspecified severity|, uncomplicated|Other | other|',''), ' and ', ' or ') as concept_name, -- other rules
target_concept_id, target_concept_code, 
replace (target_concept_name, 'Primary malignant ', 'Malignant ') as target_concept_name -- in oncology primary malignant = malignant for now
from orig_map
;
drop table if exists scratch.scratch_ddymshyt.f_chap_map_no_eq 
;
--exlude those that mapped by name 1 to 1
create table scratch.scratch_ddymshyt.f_chap_map_no_eq as
select * from scratch.scratch_ddymshyt.f_chap_mapped where concept_id
not in (select concept_id from scratch.scratch_ddymshyt.f_chap_mapped where lower (concept_name ) = replace (lower (target_concept_name) , 'primary malignant ', 'malignant ') -- equalize the primary malignant and malignant
or regexp_replace (lower (concept_name ), '[[:<:]]([[:alpha:]]+?)(?:es|s)[[:>:]]',  '\1',  'g') = lower (target_concept_name) --in case skills are used instead of skill
-- "-" can be null or can be space
or regexp_replace (lower (concept_name ), '-',  '',  'g') = lower (target_concept_name) 
or regexp_replace (lower (concept_name ), '-',  ' ',  'g') = lower (target_concept_name) 
or regexp_replace (lower (target_concept_name  ), '-',  '',  'g') = lower (concept_name) 
or regexp_replace (lower (target_concept_name  ), '-',  ' ',  'g') = lower (concept_name) 
--original name
or lower (orig_source_name ) = lower (target_concept_name) 
)
;
