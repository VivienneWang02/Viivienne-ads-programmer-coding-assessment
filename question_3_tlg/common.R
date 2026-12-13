library(dplyr)
# Use the provided ADaM datasets, not the independent Q2 output.
# Safety population is an explicit reporting assumption.
pop <- pharmaverseadam::adsl %>% filter(SAFFL == 'Y', !is.na(ACTARM), ACTARM != '') %>%
  select(USUBJID, ACTARM)
stopifnot(!anyDuplicated(pop$USUBJID), nrow(pop) > 0)
teae <- pharmaverseadam::adae %>% filter(TRTEMFL == 'Y') %>%
  select(-any_of('ACTARM')) %>% inner_join(pop, by='USUBJID')
