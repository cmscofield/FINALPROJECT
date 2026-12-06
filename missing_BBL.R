#BIN matching for addresses geocoder.nyc could not find

library (tidyverse)
library (stringr)

#list of addresses that geocoder.nyc could not find
missing_mci_addresses_w_binbbl <- read_csv("mci_addresses_w_binbbl.csv") |> 
  filter(`_status` == "Failed") |> #this has 29 rows - consistent with the "Rachel to Check" sheet 
  filter(!is.na(`BLDG ADDRESS`)) |> # Drops the 29th row where BLDG ADDRESS is NA
  mutate(row_id = row_number() # Split "445 TO 465 WEST ST, NEW YORK, NY 10014" into 3 parts by comma
  )


#read in Property address directory file downloaded from https://data.cityofnewyork.us/City-Government/Property-Address-Directory/bc8t-ecyu/about_data
PAD <- read_csv(
  "C:/Users/rache/FINALPROJECT/PAD/bobaadr.txt",
  col_select = c("boro", "block", "lot", "bin", "lhnd", "hhnd", "stname"),
  col_types  = cols(.default = "c")
)

#To match the addresses with the PAD, I need clean street names. The following code was developed with the assistance of Gemini but checked by a human
street_replacements <- c(
  "\\bW\\b"    = "WEST",
  "\\bE\\b"    = "EAST",
  "\\bN\\b"    = "NORTH",
  "\\bS\\b"    = "SOUTH",
  "\\bST\\b"   = "STREET",
  "\\bAVE\\b"  = "AVENUE",
  "\\bBLVD\\b" = "BOULEVARD",
  "\\bPL\\b"   = "PLACE",
  "\\bRD\\b"   = "ROAD",
  "\\bDR\\b"   = "DRIVE",
  "\\bPKWY\\b" = "PARKWAY",
  "(\\d+)(ST|ND|RD|TH)\\b" = "\\1")
  
#Separating street names, house number ranges, city, zip and borough. The following code was developed with the assistance of Gemini but checked by a human

clean_address_missing <- missing_mci_addresses_w_binbbl |>
  separate_wider_delim(
    `BLDG ADDRESS`,
    delim = ",",
    names = c("street_part", "city_part", "state_zip"),
    too_few = "align_start",
    cols_remove = FALSE
  ) |>
  # Extract low_raw, optional high_raw, and raw_st in one regex pass
  separate_wider_regex(
    street_part,
    patterns = c(
      "^\\s*",
      low_raw = "[\\d\\-]+",
      to_high = "(?:\\s+TO\\s+[\\d\\-]+)?",
      "\\s+",
      raw_st  = ".+$"
    ),
    too_few = "debug"
  ) |>
  mutate(
    high_raw = if_else(
      to_high != "",
      str_remove(to_high, "^\\s*TO\\s+"),
      low_raw
    )
  ) |>
  # Split hyphenated house numbers into two numeric parts (e.g., "150-41" -> 150 and 41)
  separate_wider_delim(low_raw,  delim = "-", names = c("in_low_1", "in_low_2"),   too_few = "align_start", cols_remove = FALSE) |>
  separate_wider_delim(high_raw, delim = "-", names = c("in_high_1", "in_high_2"), too_few = "align_start", cols_remove = FALSE) |>
  mutate(
    # If there was no "TO", set high house number equal to low house number
    in_high_1 = coalesce(in_high_1, in_low_1),
    in_high_2 = coalesce(in_high_2, in_low_2),
    
    # Map ZIP code to NYC Borough code
    zip_code = str_trim(str_remove(state_zip, "^\\s*NY\\s*")),
    boro = case_when(
      str_starts(zip_code, "100|101|102")     ~ "1",
      str_starts(zip_code, "104")             ~ "2",
      str_starts(zip_code, "112")             ~ "3",
      str_starts(zip_code, "111|113|114|116") ~ "4",
      str_starts(zip_code, "103")             ~ "5"
    ),
    
    # Normalize street name to match PAD
    stname_norm = raw_st |>
      str_to_upper() |>
      str_replace_all(street_replacements) |>
      str_replace("^GRAND CENTRAL$", "GRAND CENTRAL PARKWAY") |>
      str_squish(),
    
    # Convert house numbers to sortable integers & compute even/odd parity
    in_is_hyphen = str_detect(low_raw, "-"),
    across(c(in_low_1, in_low_2, in_high_1, in_high_2), ~ as.integer(str_remove_all(.x, "\\D"))),
    in_low_val   = if_else(in_is_hyphen, in_low_1 * 100000L + in_low_2, in_low_1),
    in_high_val  = if_else(in_is_hyphen, in_high_1 * 100000L + in_high_2, in_high_1),
    in_parity    = if_else(in_is_hyphen, in_low_2, in_low_1) %% 2L
  )

#Cleaning PAD, The following code was developed with the assistance of Gemini but checked by a human
PAD_clean <- PAD |>
  mutate(
    across(everything(), str_trim),
    stname = str_squish(str_to_upper(stname))
  ) |>
  filter(
    boro %in% unique(na.omit(clean_address_missing$boro)),
    stname %in% unique(na.omit(clean_address_missing$stname_norm)),
    lhnd != "",
    hhnd != ""
  ) |>
  separate_wider_delim(lhnd, delim = "-", names = c("pad_low_1", "pad_low_2"),   too_few = "align_start", cols_remove = FALSE) |>
  separate_wider_delim(hhnd, delim = "-", names = c("pad_high_1", "pad_high_2"), too_few = "align_start", cols_remove = FALSE) |>
  mutate(
    pad_is_hyphen = str_detect(lhnd, "-"),
    across(c(pad_low_1, pad_low_2, pad_high_1, pad_high_2), ~ suppressWarnings(as.integer(str_remove_all(.x, "\\D")))),
    pad_low_val   = if_else(pad_is_hyphen, pad_low_1 * 100000L + pad_low_2, pad_low_1),
    pad_high_val  = if_else(pad_is_hyphen, pad_high_1 * 100000L + pad_high_2, pad_high_1),
    pad_parity    = if_else(pad_is_hyphen, pad_low_2, pad_low_1) %% 2L,
    matched_bbl   = paste0(boro, str_pad(block, 5, pad = "0"), str_pad(lot, 4, pad = "0")),
    pad_range     = paste0(lhnd, " - ", hhnd, " ", stname)
  )

#Matching addresses based on borough, street name, format (Staten Island Addresses are formatted as XX-XX), parity (only matching even number addresses with even numbers within ranges to ensure buildings are on the same side of the street), and overlap (address ranges within PAD ranges).This code was developed with the assistance of Gemini but checked by a human 
matched_summary <- clean_address_missing |>
  inner_join(
    PAD_clean,
    by = c("boro" = "boro", "stname_norm" = "stname"),
    relationship = "many-to-many"
  ) |>
  filter(
    in_is_hyphen == pad_is_hyphen,
    in_parity == pad_parity,
    !(pad_high_val < in_low_val | pad_low_val > in_high_val)
  ) |>
  group_by(row_id) |>
  summarise(
    pad_matched_bin   = paste(unique(bin), collapse = "; "),
    pad_matched_bbl   = paste(unique(matched_bbl), collapse = "; "),
    pad_matched_range = paste(unique(pad_range), collapse = "; "),
    .groups = "drop"
  ) #produced 26 obs. meaning it was unable to match two addresses. Will do those by hand. 

final_matched <- missing_mci_addresses_w_binbbl |>
  left_join(matched_summary, by = "row_id") |>
  select(-row_id)

write_csv(final_matched, "C:/Users/rache/FINALPROJECT/matched_mci_addresses.csv")
