## -----------------------------------------------------------------------------
#| label: setup
#| messages: false

# packages 

library(yamlet)
library(dplyr)
library(magrittr)
library(tibble)
library(ggplot2)
library(wrangle)
library(tablet)
library(kableExtra)

# example data

x <- tribble(
  ~SUBJID,  ~STUDY, ~STUDYC,   ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '101-01', 101,    'ABC-101',  45,   0,    70,  0,     1,     20,   NA,
  '101-01', 101,    'ABC-101',  45,   0,    70,  1,     0,     NA,    1,
  '101-02', 101,    'ABC-101',  50,   1,    75,  0,     1,     40,   NA,
  '101-02', 101,    'ABC-101',  50,   1,    75,  2,     0,     NA,   10,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  0,     1,     20,   NA,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  4,     0,     NA,    5,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  0,     1,     40,   NA,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  8,     0,     NA,    3
)

# example decorations

x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
STUDYC: Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1, Other: 2]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

# blood pressure data

y <- tribble(
  ~SUBJID,  ~STUDY, ~STUDYC,    ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '201-01', 201,    'XYZ-201',  55,   1,    80,  4,     0,     NA,    130,
  '201-02', 201,    'XYZ-201',  35,   0,    65,  8,     0,     NA,    120
)



## -----------------------------------------------------------------------------
x %>% decorate_groups(SUBJID, TIME, EVID) %>% decorations_groups
x %>% decorate_groups(SUBJID, TIME, EVID) %>% group_by_decorations %>% status


## -----------------------------------------------------------------------------
label <- 'Protocol'
x %>% decorations(STUDY)
x %>% modify(STUDY, title = label) %>% decorations(STUDY)
x %>% modify(STUDY, title = .env$label) %>% decorations(STUDY)


## -----------------------------------------------------------------------------
# notice that y has no decorations

y %>% decorations

# actually, we can decorate y using x!

y %>% decorate(x) %>% decorations # no additional rows

# we can bind x and y to combine rows and decorations

x %>% bind_rows(y) %>% resolve

# if y has conflicting decorations, those in x take precedence

x %>% bind_rows(decorate(y, 'SEX: [ Sex, [ Female: 0, Male: 1]]')) %>% decorations(SEX)



## -----------------------------------------------------------------------------
bind_rows(x %>% slice(0), rev(y)) %>% resolve



## -----------------------------------------------------------------------------
z <- bind_rows(
  x %>% mutate(TYPE = ifelse(EVID == 1, 0, 1)),
  y %>% mutate(TYPE = 2)
)
z %<>% arrange(SUBJID, TIME, EVID, TYPE)

# now DV has two meanings, depending on TYPE.
# we (re)decorate.

z %<>% redecorate('
TYPE:   [ DV Type, [ Dose: 0, PK: 1, PD: 2 ]]
DV:     [
          label: [
            TYPE == 0: (Dose Record),
            TYPE == 1: Plasma Drug Concentration,
            TYPE == 2: Systolic Blood Pressure
          ],
          guide: [
            TYPE == 0: (Dose Record),
            TYPE == 1: ng/mL,
            TYPE == 2: 1/min
          ]
        ]
')

# now DV has ambiguous decorations

z %>% decorations(DV)

# but the relevant decorations are "promoted"
# when data is filtered to one condition
# essential skill for plotting!

z %>% filter(TYPE == 2) %>% decorations(DV)




## -----------------------------------------------------------------------------
z %<>% mutate(STUDY = STUDY %>% mimic(STUDYC)) %>% select(-STUDYC)
z
z %>% resolve



## -----------------------------------------------------------------------------
z %>% enumerate(STUDY, STUDYC = resolve(STUDY))


## -----------------------------------------------------------------------------
z %<>% mutate(SUBJID = codify(SUBJID, offset = 1000))
# z$SUBJID %<>% codify(offset = 1000) # cleaner

z %>% itemize(SUBJID, DECODE = resolve(SUBJID))
              


## -----------------------------------------------------------------------------
demog <- x %>% 
  filter(EVID == 1) %>% 
  group_by(SUBJID) %>% 
  constant %>% 
  select(-c(EVID, DV, STUDY, TIME, STUDYC))

demog

demog %>% decorations(AMT)
demog %<>% as_categorical(AMT)
demog %>% decorations(AMT)

demog %>%
  group_by(AMT) %>%
  select(AMT, AGE, SEX, WT) %>%
  resolve %>%
  tablet(Missing ~ NULL) %>%
  as_kable %>%
  kable_classic



## -----------------------------------------------------------------------------
x %>%
  group_by(SUBJID) %>%
  constant %>%
  mutate(STUDY = STUDY %>% mimic(STUDYC)) %>%
  group_by(STUDY) %>%
  select(STUDY, AGE, WT) %>%
  summarize(
    AGE = mean(AGE) %>% signif(3), 
    WT = mean(WT) %>% signif(3),
    N = n()
  ) %>%
  decorate(x) %>%
  resolve %>%
  modify(-STUDY, -N, name = title) %>% 
  modify(STUDY, name = label) %>%
  kbl %>%
  kable_classic



## -----------------------------------------------------------------------------
x%$% EVID %>% attr('guide')
x%$% EVID %>% drop_unused %>% attr('guide')
x %>% drop_unused %>% decorations(EVID)
x %>% resolve %>% drop_unused %>% decorations(EVID)


## -----------------------------------------------------------------------------

# Here we introduce an NA value of a categorical value.
# Then we redecorate to make NA a recognized level (label optional).
# resolve(exclude = NULL) makes it show up as a separate row.

x %>%
  group_by(SUBJID) %>%
  constant %>%
  mutate(SEX = case_when(SUBJID == '101-01' ~ NA, TRUE ~ SEX)) %>%
  redecorate('SEX: [ Sex, [ Female: 0, Male: 1, Unreported: NA ]]') %>%
  group_by(STUDY) %>%
  select(STUDY, AGE, WT, SEX) %>%
  resolve(exclude = NULL) %>%
  tablet(Missing ~ NULL) %>%
  as_kable %>%
  kable_classic



## -----------------------------------------------------------------------------
x %>% decorations(EVID)
x %>% 
  modify(EVID, guide = c(guide, list(`Dose-Reset` = 4))) %>%
  decorations(EVID)


## -----------------------------------------------------------------------------
x %<>% modify(EVID, guide = c(guide, list(4)))
attr(x$EVID, 'guide')
attr(x$EVID, 'guide') %<>% reorder(`4`, everything())
attr(x$EVID, 'guide') %>% class


