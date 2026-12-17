## -----------------------------------------------------------------------------
#| label: setup
#| include: false
library(yamlet)
library(dplyr)
library(magrittr)
library(tibble)
library(ggplot2)


## -----------------------------------------------------------------------------
x <- tribble(
  ~SUBJID,  ~STUDY, ~AGE, ~SEX, ~WT, ~TIME, ~EVID, ~AMT, ~DV,
  '101-01', 101,    45,   0,    70,  0,     1,     20,   NA,
  '101-01', 101,    45,   0,    70,  1,     0,     NA,    1,
  '101-02', 101,    50,   1,    75,  0,     1,     20,   NA,
  '101-02', 101,    50,   1,    75,  2,     0,     NA,   10,
  '201-01', 201,    55,   1,    80,  0,     1,     20,   NA,
  '201-01', 201,    55,   1,    80,  4,     0,     NA,    5,
  '201-02', 201,    35,   0,    65,  0,     1,     20,   NA,
  '201-02', 201,    35,   0,    65,  8,     0,     NA,    3
)


## -----------------------------------------------------------------------------
x %<>% decorate('

SUBJID: Subject Identifier
STUDY:  Study Identifier
AGE:    [ Age, year ]
SEX:    [ Sex, [ Male: 1, Female: 0 ]]
WT:     [ Baseline Body Weight, kg ]
TIME:   [ Time Since First Dose, h ]
EVID:   [ Event Type, [ Observation: 0, Dose: 1 ]]
AMT:    [ Dose Amount, mg ]
DV:     [ Drug Concentration, ng/mL ]

')

filename <- x %>% io_csv(tempfile(fileext = '.csv'))



## -----------------------------------------------------------------------------
x <- io_csv(filename)


## -----------------------------------------------------------------------------
resolve(x)


## -----------------------------------------------------------------------------
decorations(resolve(x))


## -----------------------------------------------------------------------------
#| label: dv-time-sex
#| fig.width: 3.68
#| fig.height: 2.52

x %>%
  filter(EVID == 0) %>%
  resolve %>%
  ggplot(aes(TIME, DV, color = SEX)) + 
  geom_point() +
  theme_bw()

