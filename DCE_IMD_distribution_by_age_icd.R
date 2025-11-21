### Preamble ###
pkgs <- c("readr", "dplyr", "tidyr", "purrr", "tibble")

missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "),
       "\nInstall them with install.packages().")
}

invisible(lapply(pkgs, library, character.only = TRUE))
###############


### Input file processing ###
episodes <- read_csv(
  "icd_imd.csv",
  col_types = cols(
    icd      = col_character(),
    age      = col_integer(),
    imd      = col_integer(),
    episodes = col_double()
  )
)

### Construct age bands ###
# [age_lower, age_upper], inclusive

## Each age value is the lower bound of a band, and the upper bound is inferred as -1 from next lower bound.
# To PD: this is an assumption, feel free to adjust.
age_breaks <- sort(unique(episodes$age))

age_bands <- tibble(
  age       = age_breaks,
  age_lower = age_breaks,
  age_upper = c(age_breaks[-1] - 1L, 120L)  # To PD: last band assumed to end at 120, feel free to adjust.
) %>%
  mutate(
    band_width = age_upper - age_lower + 1L
  )

episodes_banded <- episodes %>%
  left_join(age_bands, by = "age")



### Function: compute IMD distribution for given TA ###

compute_imd_distribution <- function(data,
                                     icd_codes,
                                     age_min = -Inf,
                                     age_max = Inf) {
  # allow NA inputs
  if (is.na(age_min)) age_min <- -Inf
  if (is.na(age_max)) age_max <- Inf
  
  tmp <- data %>%
    filter(icd %in% icd_codes) %>%
    mutate(
      # intersection of [age_lower, age_upper] with [age_min, age_max]
      overlap_lower = pmax(age_lower, age_min),
      overlap_upper = pmin(age_upper, age_max),
      overlap_width = pmax(0, overlap_upper - overlap_lower + 1),
      prop_in_range = overlap_width / band_width,
      episodes_in_range = episodes * prop_in_range
    )
  
  # Case 1: ICD codes not found at all
  if (nrow(tmp) == 0L) {
    return(
      tibble(
        imd            = 1:5,
        episodes       = 0,
        total_episodes = 0,
        prop           = NA_real_
      )
    )
  }
  
  # Case 2: ICDs exist, but no episodes fall in this age range
  if (!any(tmp$episodes_in_range > 0, na.rm = TRUE)) {
    return(
      tibble(
        imd            = 1:5,
        episodes       = 0,
        total_episodes = 0,
        prop           = NA_real_
      )
    )
  }
  
  tmp %>%
    group_by(imd) %>%
    summarise(
      episodes = sum(episodes_in_range, na.rm = TRUE),
      .groups  = "drop"
    ) %>%

    tidyr::complete(imd = 1:5, fill = list(episodes = 0)) %>%
    mutate(
      total_episodes = sum(episodes),
      prop           = episodes / total_episodes
    ) %>%
    arrange(imd)
}


### Test for function ###
# To PD: please skip the entirety from this row, all the way to row 130. They are not needed.
debug_TA1 <- episodes_banded %>%
  filter(icd %in% c("A00", "A01")) %>%
  mutate(
    overlap_lower = pmax(age_lower, 18),
    overlap_upper = pmin(age_upper, Inf),
    overlap_width = pmax(0, overlap_upper - overlap_lower + 1),
    prop_in_range = overlap_width / band_width,
    episodes_in_range = episodes * prop_in_range
  )

debug_TA1 %>%
  group_by(imd) %>%
  summarise(episodes = sum(episodes_in_range), .groups = "drop")

compute_imd_distribution(
  data      = episodes_banded,
  icd_codes = c("A00", "A01"),
  age_min   = 18,
  age_max   = Inf
)



### Creating mock TA list ###
# To PD: in reality, you could either input these, or load a csv given to you. Just note that ICD10 should be a list-column.
ta_definitions <- tribble(
  ~ta_id, ~ta_name,                ~age_min, ~age_max, ~icd_codes,
  "TA1",  "Adult condition A",       18,       NA,       list(c("A00", "A01")),
  "TA2",  "Paediatric condition B",  NA,       12,       list(c("A02", "A03", "A04")),
  "TA3",  "Teen condition C",        13,       17,       list(c("A05")),
  "TA4",  "All ages condition D",    NA,       NA,       list(c("A06", "A07"))
)


### Invoking function ###
ta_imd <- ta_definitions %>%
  rowwise() %>% 
  mutate(
    imd_distribution = list(
      compute_imd_distribution(
        data      = episodes_banded,
        icd_codes = unlist(icd_codes),
        age_min   = age_min,
        age_max   = age_max
      )
    )
  ) %>%
  ungroup()