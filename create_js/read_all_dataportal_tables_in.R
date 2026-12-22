#rm(list=ls())
source("create_js/config.R")
options(useFancyQuotes = FALSE)
options(timeout = 300) #(MG)

# original read from Excel file
#eq_codes <- read.xlsx(paste0(data_source_root,"EQ codes and table details.xlsx"), sheet = "Equality Codes")

# Rather than use the Excel file, hardcode the relevant data into the R code (MG)

eq_codes <- tibble(
  Equality.Group = c("Age", "Age","Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age"
                     , "Age", "Age", "Age", "Age", "Age", "Age", "Age", "Age","Age", "Age"
                     , "Men and women generally", "Men and women generally"
                     , "Marital status", "Marital status", "Marital status", "Marital status", "Marital status", "Marital status", "Marital status", "Marital status", "Marital status", "Marital status"
                     , "Persons with a disability and persons without", "Persons with a disability and persons without"
                     , "Religious belief", "Religious belief", "Religious belief", "Religious belief", "Religious belief", "Religious belief", "Religious belief", "Religious belief"
                     , "Sexual orientation", "Sexual orientation", "Sexual orientation"
                     , "Persons with dependants and persons without", "Persons with dependants and persons without", "Persons with dependants and persons without", "Persons with dependants and persons without", "Persons with dependants and persons without"
                     #, "Racial Group ", "Racial Group", "Racial Group" (MG)
                     , "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group", "Ethnic Group"
                     , "Political opinion", "Political opinion", "Political opinion", "Political opinion"),
  Code  = c("EQ101", "EQ127", "EQ119", "EQ126", "EQ120", "EQ121", "EQ129", "EQ102", "EQ107", "EQ133", "EQ128", "EQ115", "EQ122", "EQ116", "EQ117", "EQ130", "EQ118", "EQ111", "EQ103", "EQ123", "EQ112", "EQ108", "EQ124", "EQ113", "EQ104", "EQ125", "EQ131", "EQ109", "EQ114", "EQ132", "EQ105", "EQ110", "EQ106"
            , "EQ201", "EQ202"
            , "EQ301", "EQ310", "EQ302", "EQ303", "EQ304", "EQ305", "EQ306", "EQ307", "EQ308", "EQ309"
            , "EQ401", "EQ402"
            , "EQ501", "EQ502", "EQ503", "EQ504", "EQ505", "EQ506", "EQ507", "EQ508"
            , "EQ601", "EQ602", "EQ603"
            , "EQ701", "EQ702", "EQ703", "EQ704", "EQ705"
            #, "EQ801", "EQ802", "EQ803" (MG)
            , "EQ1001", "EQ1002", "EQ1003", "EQ1004", "EQ1005", "EQ1006", "EQ1007", "EQ1008", "EQ1009", "EQ1010", "EQ1011", "EQ1012", "EQ1013", "EQ1014"
            , "EQ901", "EQ902", "EQ903", "EQ904")
)



#trim leading and trailing whitespaces
trim <- function( x ) {
  gsub("(^[[:space:]]+|[[:space:]]+$)", "", x)
}
eq_codes <- as.data.frame(lapply(eq_codes,trim))

#create new column to call upon values in Equality Group column
eq_codes <- eq_codes %>% 
  mutate(Eq_grp_short = case_when(
    Equality.Group == "Age" ~ "age",
    Equality.Group == "Men and women generally" ~ "sex",
    Equality.Group == "Marital status" ~ "marital",
    Equality.Group == "Persons with a disability and persons without" ~ "disab",
    Equality.Group == "Religious belief" ~ "religion",
    Equality.Group == "Sexual orientation" ~ "ori",
    Equality.Group == "Persons with dependants and persons without" ~ "depend",
    #Equality.Group == "Racial Group" ~ "race",
    Equality.Group == "Ethnic Group" ~ "ethnic",
    Equality.Group == "Political opinion" ~ "political"
  ),
  eq_grp_display = case_when(
    Equality.Group == "Age" ~ "Age Group",
    Equality.Group == "Men and women generally" ~ "Sex",
    Equality.Group == "Marital status" ~ "Marital Status",
    Equality.Group == "Persons with a disability and persons without" ~ "Disability Status",
    Equality.Group == "Religious belief" ~ "Religious Belief",
    Equality.Group == "Sexual orientation" ~ "Sexual Orientation",
    Equality.Group == "Persons with dependants and persons without" ~ "Dependant Status",
    #Equality.Group == "Racial Group" ~ "Racial Group",
    Equality.Group == "Ethnic Group" ~ "Ethnic Group",
    Equality.Group == "Political opinion" ~ "Political Opinion"
  ))


# this was created because age eq grp(refer excel) doesnt have a logic to the order in which they occur(ie eq115 and eq107 occur before 
# eq103). since the code will pick things up in ascending order, a new order had to be specified. else wrong values will be plotted to each 
# age eq grp. 
eq_codes_list_short <- tapply(eq_codes$Code, eq_codes$Eq_grp_short, c)

eq_codes_list_short[[1]] <- c("EQ101", "EQ127", "EQ119", "EQ126", "EQ120", "EQ121", "EQ129", "EQ102", "EQ107", "EQ133", "EQ128", "EQ115", "EQ122", "EQ116", "EQ117", "EQ130", "EQ118", "EQ111", "EQ103", "EQ123", "EQ112", "EQ108", "EQ124", "EQ113", "EQ104", "EQ125", "EQ131", "EQ109", "EQ114", "EQ132", "EQ105", "EQ110", "EQ106")
eq_codes_list_short[[4]] <- c("EQ1001", "EQ1004", "EQ1005", "EQ1006", "EQ1007", "EQ1008", "EQ1009", "EQ1010", "EQ1011", "EQ1012", "EQ1013", "EQ1014","EQ1002", "EQ1003")


#similar reasons to the above r looks up values in alphabetical order.ethnic grp will get mapped to the eq grps of persons with dependants(since we call it 'depend' to shorten the name rather than 'personswithdep')which makes r map eq1001 to ethnic grp rather than depe.this is a temporary fix unlike the one above and will need revisiting on a later date to rename eq grp short.
eq_codes_list_full <- tapply(eq_codes$Code, eq_codes$Equality.Group, c)
names(eq_codes_list_full) <- c("Age","Persons with dependants and persons without","Persons with a disability and persons without","Racial Group","Marital status","Sexual orientation","Political opinion","Religious belief","Men and women generally")

# specific the rows below so they match the order above (MG)
eq_codes_list_full[[1]] <- c("EQ101", "EQ127", "EQ119", "EQ126", "EQ120", "EQ121", "EQ129", "EQ102", "EQ107", "EQ133", "EQ128", "EQ115", "EQ122", "EQ116", "EQ117", "EQ130", "EQ118", "EQ111", "EQ103", "EQ123", "EQ112", "EQ108", "EQ124", "EQ113", "EQ104", "EQ125", "EQ131", "EQ109", "EQ114", "EQ132", "EQ105", "EQ110", "EQ106")
eq_codes_list_full[[2]] <- c("EQ701", "EQ702", "EQ703", "EQ704", "EQ705")
eq_codes_list_full[[3]] <- c("EQ401", "EQ402")
eq_codes_list_full[[4]] <- c("EQ1001", "EQ1004", "EQ1005", "EQ1006", "EQ1007", "EQ1008", "EQ1009", "EQ1010", "EQ1011", "EQ1012", "EQ1013", "EQ1014","EQ1002", "EQ1003")
eq_codes_list_full[[5]] <- c("EQ301", "EQ310", "EQ302", "EQ303", "EQ304", "EQ305", "EQ306", "EQ307", "EQ308", "EQ309")
eq_codes_list_full[[6]] <- c("EQ601", "EQ602", "EQ603")
eq_codes_list_full[[7]] <- c("EQ901", "EQ902", "EQ903", "EQ904")
eq_codes_list_full[[8]] <- c("EQ501", "EQ502", "EQ503", "EQ504", "EQ505", "EQ506", "EQ507", "EQ508")
eq_codes_list_full[[9]] <- c("EQ201", "EQ202")

#lookup table to lookup eq codes for javascript function
lookup_table_eq_code <- c()
lookup_table_eq_code <- paste0(
  "export const lookup_table_eq_code = {",
  paste(
    sapply(names(eq_codes_list_short), function(name) {
      values <- paste0("'",eq_codes_list_short[[name]],"'", collapse = ",")
      paste0(name, ": [", values, "]")
    }),
    collapse = ", "
  ),
  " };"
)

eq_codes_filtered <- eq_codes %>% 
  distinct(Eq_grp_short, .keep_all = T)
display_grp_list <- as.list(eq_codes_filtered$eq_grp_display)
names(display_grp_list) <- eq_codes_filtered$Eq_grp_short

#lookup table to lookup the fullname of eq grp
lookup_table_display_grp <- c()
lookup_table_display_grp <- paste0(
  "export const lookup_table_display_grp = {",
  paste(
    sapply(names(display_grp_list), function(name) {
      values <- paste0("'",display_grp_list[[name]],"'", collapse = ",")
      paste0(name, ": [", values, "]")
    }),
    collapse = ", "
  ),
  " };"
)

# original read from Excel
# read in the eq codes of measures needed from the excel provided
# eq_tables_needed <- read.xlsx(paste0(data_source_root,"EQ codes and table details.xlsx"), sheet = "Table Matrix") %>%
#   select(Table.Code) %>%
#   distinct(Table.Code, .keep_all = T)
# eq_tables_needed <- as.character(eq_tables_needed$Table.Code)

# Rather than use the Excel file, hardcode the relevant data into the R code (MG)
eq_tables_needed <- c("INCDEPINEQEQ", "ARTCULEQ", "SPORTSEQ", "WALKCYCEQ", "PUBTRANSEQ", "LIFESATEQ", "SELFEFFEQ"
                      , "LONEEQ", "SHARCOMEQ", "SAFETOWNEQ", "RESPECTEQ", "CULTIDEQ", "COMRELEQ", "REFWELEQ"
                      , "PREJUDEQ", "REFCONEQ", "ASYALLEQ", "CULRICEQ", "PUBBODEQ", "RACPREEQ", "ORGMECEQ"
                      , "C21500EQ", "C21501EQ", "C21502EQ", "C21503EQ", "HSECIGEQ", "HSSMOKEQ", "HSGENHEQ"
                      , "HSNSMOKEQ", "SARQL3FEEQ", "SARQL2FEEQ", "SAHLAFEEQ", "SLSAEQ", "DESCEQ",
                      "RURALPOPEQ", "LANDDESEQ", "FARMTYPEEQ","FARMSIZEEQ")

eq_tables_needed <- read.csv(paste0(data_source_root, "all_equality_tables.csv")) %>%
  filter(SecondaryProductCode %in% c("EQES", "EQHSC", "EQMPC", "EQTEC", "EQWPB", "EQMCJ"))
eq_tables_needed <- eq_tables_needed$MatrixCode

census_equality_tables <- read.csv(paste0(data_source_root, "census_equality_tables.csv")) %>%
  select("MatrixCode", "OtherSecondarySubject", "OtherSecondaryProduct")

all_equality_tables <- read.csv(paste0(data_source_root, "all_equality_tables.csv")) %>%
  select("MatrixCode", "PrimaryProduct", "PrimarySubject")

measure_titles <- read.xlsx(paste0(data_source_root, "Table Codes.xlsx")) %>%
  filter(prc_code %in% c("EQES", "EQHSC", "EQMPC", "EQTEC", "EQWPB")) %>%
  select(MatrixCode = MtrCode, MtrTitle)

associated_themes_df <- left_join(all_equality_tables, census_equality_tables, by = "MatrixCode")
associated_themes_df <- associated_themes_df %>%		
  mutate(
    OtherSecondaryProduct =
      ifelse(
        PrimaryProduct == "Census 2021",
        paste0(OtherSecondaryProduct, " (Census 2021)"),
        OtherSecondaryProduct
      ))
associated_themes_df_primary <- associated_themes_df
measure_titles <- left_join(measure_titles, associated_themes_df_primary, by = "MatrixCode") %>%
  select(MtrTitle, MatrixCode, OtherSecondaryProduct)

associated_themes_df <- associated_themes_df %>%
  mutate(
    PrimarySubject = if_else(
      PrimarySubject == "Census",
      OtherSecondarySubject,
      PrimarySubject
    )
  ) %>%
  select("Long.Name" = MatrixCode, "Associated Theme" = PrimarySubject)

# All metadata from data portal read in:
data_portal <- jsonlite::fromJSON(txt = "https://ws-data.nisra.gov.uk/public/api.restful/PxStat.Data.Cube_API.ReadCollection")$link$item

dataset_long_names <- intersect(eq_tables_needed,data_portal$extension$matrix)
excluded_dfs <- c("LIFESATEQ", "INCDEPINEQEQ")

dataset_long_names <- dataset_long_names[!dataset_long_names %in% excluded_dfs]

dataset_short_names <- ifelse(
  grepl("^C215", dataset_long_names),
  paste0("c", substr(dataset_long_names, 4, 6)),
  ifelse(
    grepl("^SARQL", dataset_long_names),
    paste0("sar", substr(dataset_long_names, 6, 6)),
    ifelse(
      grepl("^FARM", dataset_long_names),
      paste0("f", substr(dataset_long_names, 5, 7)),
      ifelse(
        grepl("^SAHL", dataset_long_names),
        paste0("S", substr(dataset_long_names, 6, 8)),
        substr(dataset_long_names, 1, 4)
      )
    )
  )
)

#extr_var <- c(T,F,F,F,F,F,F,F,F,F,F,F,F,F,F,F,F,F,F)
data_fullnames = data.frame("Long Name" = dataset_long_names,
                            "Short Name" = dataset_short_names)

data_fullnames <- left_join(data_fullnames, associated_themes_df, by = "Long.Name")

all_chart_data <- c()
metadata_titles <- c()
metadata_long <- c()
theme_titles <- c()

theme_dataset <- data.frame(Title = c(),
                            Theme = c(),
                            Code = c())
all_emails <- c()

dataset_short_names_lookup <- c()
dataset_long_names_lookup <- c()

# function to get department names from emails
find_department_name <- function(emails){
  if (grepl("census@nisra.gov.uk",emails)){
    return ("dof")
  } else if (grepl("health-ni.gov.uk",emails)){
    return ("doh")
  } else if (grepl("education-ni.gov.uk",emails)){
    return ("de")
  } else if (grepl("ASRB@infrastructure-ni.gov.uk",emails)){
    return ("dfi")
  } else if (grepl("justice-ni.gov.uk",emails)){
    return ("doj")
  } else if (grepl("communities-ni.gov.uk",emails)){
    return ("dfc")
  } else if (grepl("economy-ni.gov.uk",emails)){
    return ("dfe")
  } else if (grepl("daera-ni.gov.uk",emails)){
    return ("daera")
  } else if (grepl("finance-ni.gov.uk",emails)){
    return ("dof")
  } else if (grepl("executiveoffice-ni.gov.uk",emails)){
    return ("teo")
  } else if (grepl("nisra.gov.uk",emails)){
    return ("dof")
  } else{
    return ("Not a valid Department")
  }
}
# example data processing loop

append_census_from_matrix <- function(title, dataset_long, measure_titles) {
  
  # Get dataset_long's matrix code (assuming 1 value)
  matrix_code <- dataset_long_dfs$MatrixCode
  
  # Find matching row in measure_titles
  row <- measure_titles %>% 
    filter(MatrixCode == matrix_code)
  
  if (nrow(row) == 0) {
    return(title)   # No matching matrix code
  }
  
  osp <- row$OtherSecondaryProduct[1]
  
  # Extract "(Census ...)" text
  match <- str_extract(osp, "\\(Census[^)]*\\)")
  
  if (!is.na(match) && !str_detect(title, fixed(match))) {
    return(paste(title, match))
  }
  
  return(title)
}

dataset_long_df <- data.frame("Long.Name" = dataset_long_names)
dataset_long_df <- left_join(dataset_long_df, associated_themes_df, by = "Long.Name")

for (i in 1:length(dataset_long_names)) {
#for (i in 24) {

  dataset_short <- dataset_short_names[i]
  dataset_long <- dataset_long_names[i]
  dataset_long_theme <- dataset_long_df$`Associated Theme`[i]
  
  #extra_var <- extr_var[i]
  
  json_data <- jsonlite::fromJSON(
    txt = transform_URL(paste0(
      "https://ws-data.nisra.gov.uk/public/api.jsonrpc?data=%7B%22jsonrpc%22:%222.0%22,%22method%22:%22PxStat.Data.Cube_API.ReadDataset%22,%22params%22:%7B%22class%22:%22query%22,%22id%22:%5B%5D,%22dimension%22:%7B%7D,%22extension%22:%7B%22pivot%22:null,%22codes%22:false,%22language%22:%7B%22code%22:%22en%22%7D,%22format%22:%7B%22type%22:%22JSON-stat%22,%22version%22:%222.0%22%7D,%22matrix%22:%22",
      dataset_long,"%22%7D,%22version%22:%222.0%22%7D%7D"
    ))
  )
  
  if (length(json_data$result$dimension) == 3){
    extra_var <- F
  } else {extra_var <- T}
  
  csv_data = read.csv(paste0("https://ws-data.nisra.gov.uk/public/api.restful/PxStat.Data.Cube_API.ReadDataset/",dataset_long,"/CSV/1.0/"))
  
  names(csv_data)[tolower(names(csv_data)) %in% c("equality.groups", "equality.group")] <- "Equality.Groups"
  
  mapping <- list(
    age       = "Age",
    sex       = "Men and women generally",
    marital   = "Marital status",
    disab     = "Persons with a disability and persons without",
    religion  = "Religious belief",
    ori       = "Sexual orientation",
    depend    = "Persons with dependants and persons without",
    ethnic    = "Racial group",
    political = "Political opinion"
  )
  
  #################################################################################################### (MG)
  # create an all encompassing function to fix all the text issues in the notes text from the JSON file
  ####################################################################################################
  clean_note_text <- function(note_text) {
    cat("\n>>> ENTERED clean_note_text <<<\n")
    
    # ------------------------------------------------------------
    # 0. Convert literal \r\n into real newlines 
    # ------------------------------------------------------------
    note_text <- gsub("\\\\r\\\\n", "\n", note_text, perl = TRUE)
    
    # ------------------------------------------------------------
    # 1. Normalise line endings
    # ------------------------------------------------------------
    note_text <- gsub("\r\n", "\n", note_text, fixed = TRUE)
    
    # ------------------------------------------------------------
    # 2. Fix the “How do we measure this?” block
    # ------------------------------------------------------------
    note_text <- gsub(
      "[b]How do we measure this?\\n\\nFree School Meal Entitled Pupils\\n[/b]Pupils",
      "[b]How do we measure this?[/b]\n\n[b]Free School Meal Entitled Pupils[/b]\nPupils",
      note_text,
      fixed = TRUE
    )
    
    # ------------------------------------------------------------
    # 3. Normalise Section 75 headers
    # ------------------------------------------------------------
    # Fix bold wrapper inconsistencies
    note_text <- gsub("\\[b\\]Section 75 category:\\[/b\\]","[b]Section 75 category:", note_text)
    
    # Fix corrupted headers like: Section 75 category: [/b]Age[b]
    note_text <- gsub("Section 75 category:\\s*\\[/b\\]\\s*([^\\[]+)\\[b\\]",
                      "Section 75 category: \\1",
                      note_text,
                      perl = TRUE
    )
    
    # ------------------------------------------------------------
    # 4. Normalise “Variable used” lines
    # ------------------------------------------------------------
    note_text <- gsub("Variable used: \\[/b\\](.+?)\\[b\\]","[b]Variable used[/b]: \\1",
                      note_text,
                      perl = TRUE
    )
    
    # ------------------------------------------------------------
    # 5. Normalise “Breakdown available” lines
    # ------------------------------------------------------------
    note_text <- gsub("Breakdown available: \\[/b\\](.+?)\\[b\\]","[b]Breakdown available[/b]: \\1",
                      note_text,
                      perl = TRUE
    )
    
    note_text <- gsub("\\[b\\]Breakdown available:\\[/b\\]", "[b]Breakdown available[/b]:", note_text)
    note_text <- gsub("\\[b\\]Breakdown available\\[/b\\]", "[b]Breakdown available[/b]:", note_text)
    
    # Fix missing [b] tag
    note_text <- gsub("Breakdown available:\\[/b\\]\\s*([^\\n]+)","[b]Breakdown available[/b]: \\1",
                      note_text,
                      perl = TRUE
    )
    
    
    # ------------------------------------------------------------
    # 6. Normalise “Further information” header + remove empty bold tags
    # ------------------------------------------------------------
    
    # 1. Fix broken Further information header
    note_text <- gsub("\\[b\\]\\s*Further information\\s*(\\\\r\\\\n)?\\s*\\[/b\\]","[b]Further information[/b]\\\\r\\\\n",
                      note_text,
                      perl = TRUE)
    
    # 2. Remove empty bold wrappers around literal \r\n sequences
    note_text <- gsub("\\[b\\]\\s*\\n+\\s*\\[/b\\]", "\n\n", 
                      note_text, 
                      perl = TRUE)
    
    
    # 3. Remove any remaining empty [b][/b] pairs
    note_text <- gsub("\\[b\\]\\s*\\[/b\\]","",
                      note_text,
                      perl = TRUE)
    
    # ------------------------------------------------------------
    # 7. Trim leading/trailing whitespace
    # ------------------------------------------------------------
    note_text <- trimws(note_text)
    #note_text <- sub("^[[:space:]]+|[[:space:]]+$", "", note_text)
    
    # ------------------------------------------------------------
    # 8. Return cleaned note
    # ------------------------------------------------------------
    
    cat("\nDEBUG CLEANED NOTE:\n-----------------\n", note_text, "\n-----------------\n")
    
    return(note_text)
  }
  
  
  ####################################################################
  
  
  
  
  ####################################################################
  # tidy up the notes (MG)
  library(stringr)
  
  # -------------------- # 1. Define the function # ------------------------------------
  
  extract_section75_blocks <- function(note_text) {
    # 1. Normalise line breaks
    txt <- gsub("\r\n", "\n", note_text)
    
    # Insert [start] before each category header 
    txt <- gsub("(?im)^\\s*(\\[b\\])?\\s*Section 75 category(?:\\[/b\\])?","[start]\\1Section 75 category",txt,perl = TRUE)
    
    
    
    # 3. Now enforce correct [end] placement:
    # Every [start] must be followed by an [end] before the next [start] or end of text
    txt <- gsub(
      "(?s)\\[start\\](.*?)(?=\\[start\\]|$)",
      "[start]\\1[end]",
      txt,
      perl = TRUE
    )
    
    
    cat("DEBUG TEXT:\n-----------------\n", txt, "\n-----------------\n")
    
    # 4. Extract all blocks
    blocks <- stringr::str_match_all(
      txt,
      "(?s)\\[start\\](.*?)\\[end\\]")[[1]][,2]
    
    return(list(
      text = txt,
      blocks = blocks
    ))
    
  }
  
  ####################################################################
  # 2. Build the note text
  text1 <- paste(json_data$result$note, collapse = "\n")
  # 3. extract all blocks using the robust function
  #blocks <- extract_section75_blocks(text1)
  
  #normalise the headers
  text1 <- gsub("\\[b\\]Section 75 category:\\[/b\\]","[b]Section 75 category:", text1)
  #text1 <- gsub("Section 75 category: \\[/b\\]", "Section 75 category: ", text1)
  
  # Fix corrupted Section 75 headers of the form:
  # "Section 75 category: [/b]Age[b]"
  text1 <- gsub("Section 75 category:\\s*\\[/b\\]\\s*([^\\[]+)\\[b\\]","Section 75 category: \\1",text1)
  
  # Normalise "Variable used" lines
  text1 <- gsub("Variable used: \\[/b\\](.+?)\\[b\\]","[b]Variable used[/b]: \\1",text1)
  
  # Fix corrupted Breakdown available formats
  text1 <- gsub("Breakdown available: \\[/b\\](.+?)\\[b\\]","[b]Breakdown available[/b]: \\1",text1)
  text1 <- gsub("\\[b\\]Breakdown available:\\[/b\\]","[b]Breakdown available[/b]:",text1)
  text1 <- gsub("\\[b\\]Breakdown available\\[/b\\]","[b]Breakdown available[/b]:",text1)
  # Fix malformed Breakdown available lines missing [b] tag
  text1 <- gsub("Breakdown available:\\[/b\\]\\s*([^\\n]+)","[b]Breakdown available[/b]: \\1",text1)
  
  
  # Replace BBCode URLs with stable markers BEFORE block splitting (MG)
  # Example: [url=https://example.com]Example[/url]
  #   --> [[A_OPEN:https://example.com]]Example[[A_CLOSE]]
  # text1 <- gsub(
  #   "\\[url=([^]]+)\\](.*?)\\[/url\\]",
  #   "[[A_OPEN:\\1]]\\2[[A_CLOSE]]",
  #   text1,
  #   perl = TRUE
  # )
  # 
  
  note_data <- extract_section75_blocks(text1)
  blocks <- note_data$blocks
  
  
  # Remove leading whitespace and invisible characters (non breaking space), zero-width space, BOM
  blocks <- gsub("^[[:space:]\u00A0\u200B\uFEFF]+", "", blocks)
  
  # 4. Now you can inspect blocks
  blocks[1]
  blocks[2]
  
  extract_explanatory_text <- function(block) {
    
    pattern <- paste0("(?is)","\\[b\\]Breakdown available\\[/b\\]:.*?\\n+\\s*","(.+?)(?=\\n\\[b\\]|\\[end\\]|$)") # capture until next [b] or [end]
    
    
    m <- stringr::str_match(block, pattern)
    
    if (is.null(m) || is.na(m[1, 2])) {
      return(NA_character_)
    }
    
    txt <- trimws(m[1, 2])
    
    if (!nzchar(txt)) {
      return(NA_character_)
    }
    
    txt <- gsub("\\[u\\]", "<u>", txt)
    txt <- gsub("\\[/u\\]", "</u>", txt)
    
    txt
  }
  
  
  
  ####################################################################
  
  if ("EQUALGROUPS" %in% names(csv_data)) {
    csv_data <- csv_data %>%
      rename(EQGRP = EQUALGROUPS)
  }
  
  # data[ncol(data)] <- lapply(data[ncol(data)], as.numeric)
  # data[ncol(data)] <- lapply(data[ncol(data)], function(x) format(round_half_up(x,0)))
  # data[ncol(data)] <- lapply(data[ncol(data)], as.character)
  
  #csv_data$VALUE[is.na(csv_data$VALUE)] <- "null"
  
  #csv_data <- csv_data[order(csv_data$EQGRP),]
  
  ###################################################################
  #section of the loop that runs when there are no multiple measures 
  ###################################################################
  if (extra_var == FALSE){
    # csv_data = read.csv(paste0("https://ws-data.nisra.gov.uk/public/api.restful/PxStat.Data.Cube_API.ReadDataset/",dataset_long,"/CSV/1.0/"))
    # 
    # csv_data$VALUE[is.na(csv_data$VALUE)] <- "null"
    #backend data from dataportal
    metadata <- c("dataset" = dataset_short,
                  "table_code" = dataset_long,
                  "years" = paste0(json_data$result$dimension$`TLIST(A1)`$category$index[1], " - ",
                                   json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)]),
                  "start_year" = json_data$result$dimension$`TLIST(A1)`$category$index[1],
                  "end_year" = json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)],
                  "geog_level" = "ni",
                  "dataset_url" = paste0("https://data.nisra.gov.uk/table/", json_data$result$extension$matrix),
                  # "last_updated" = format(substring(json_data$updated, 1, 10), format = "%a"),
                  "name" = json_data$result$extension$contact$name,
                  "id" = gsub("STATISTIC TLIST(A1) ", "",paste(json_data$result$id, collapse = " "), fixed = TRUE),
                  "email" = json_data$result$extension$contact$email,
                  "subject" = json_data$result$extension$subject$value,
                  "product" = json_data$result$extension$product$value,
                  "title" = json_data$result$label,
                  "note" = json_data$result$note
    )
    
    # replace \r and \n with additional escape character \\r and \\n
    metadata["note"] <- gsub("\\r", "\\\\r", metadata["note"])
    metadata["note"] <- gsub("\\n", "\\\\n", metadata["note"])
    
    how_do_we_measure_match <- 
      regmatches(
        metadata["note"], 
        regexpr(
          "(?i)how do we measure this.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
          metadata["note"], perl=TRUE
        )
      )
    
    how_do_we_measure <- 
      sub(
        "(?i).*how do we measure this.*?\\\\n",
        "",
        how_do_we_measure_match,
        perl = TRUE
      )
    
    further_information_match <- 
      regmatches(
        metadata["note"], 
        regexpr(
          "(?i)further information.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
          metadata["note"], perl=TRUE
        )
      )
    
    further_info <- 
      sub(
        "(?i).*further information.*?\\\\n",
        "",
        further_information_match,
        perl = TRUE
      )
    
    urlpattern <- "\\[url=([^]]+)\\](.*?)(?:\\[/url\\]|$)"
    
    further_infor <- gsub(urlpattern, "<a href='\\1'>\\2</a>", further_info, perl = TRUE)
    
    further_information <- gsub("\\[u\\](.*?)\\[/u\\]", "<u>\\1</u>", further_infor)
    
    source_url <- 
      str_match(
        metadata["note"],
        pattern = "(?i)(Source|Sources).*?\\[url=(.*?)\\]")[,3]
    
    source_name <- 
      str_match(
        metadata["note"],
        pattern = "(?i)(Source|Sources).*?\\[url=.*?\\](.*?)(?=\\[/url\\])")[,3]
    
    metadata_titles <- c(metadata_titles, metadata["title"])
    metadata_long <- c(metadata_long, metadata["table_code"])
    
    title <- metadata['title']
    theme <- metadata['subject']
    
    theme_titles <- c(theme_titles, metadata["subject"])
    
    theme_dataset[i, c("Title", "Theme")] <- list(title, theme)
    
    all_emails <- c(all_emails,metadata["email"])
    
    names(csv_data)[tolower(names(csv_data)) == "equality.groups"] <- "Equality.Groups"
    
    ni_data <- csv_data %>% 
      filter(Equality.Groups == "Northern Ireland")
    
    #get the statitic code which is in percentages and is not named lci or uci
    ni_statistic_code <- unique(ni_data$STATISTIC[ni_data$UNIT== "%" & !grepl("LCI|UCI",ni_data$STATISTIC)])
    
    #teo wanted values to be rounded up without decimals
    ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], as.numeric)
  
    ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], as.character)
    
    ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], 
                                     function(x) {
                                       x[x == "NA"] <- "null"
                                       return (x)
                                     } )
    
    line_data <- c()
    
    # add how do we measure
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_how_do_we_measure = [",dQuote(how_do_we_measure),"];"))
    
    # add source name
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_source_name = [",dQuote(source_name),"];"))
    
    # add source url
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_source_url = [",dQuote(source_url),"];"))
    
    # add further information
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_further_information = [",dQuote(further_information),"];"))
    
    # get dataset metadata
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_metadata = {",paste(names(metadata), ":", dQuote(metadata), collapse=", "),"};"))
    
    # GET LINE CHART DATE LABELS
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_line_labels = [",paste(sQuote(unique(csv_data$TLIST.A1.)), collapse=", "),"];"))
    
    # get dataset email
    #line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_email = [",dQuote(email),"];"))
    
    # get dataset department name
    #line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_dept_name = [",dQuote(find_department_name(email)),"];"))
    # THIS EXTRA_VAR IDEA WILL NEED DEVELOPED FURTHER AS WE WILL WANT TO PULL OUT 1 & 2 ON LIV_POV FOR EXAMPLE
    # if(extra_var == T) {
    #   # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)  
    #   line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == unique(ni_data$STATISTIC)[1] & ni_data$POVERTY == 2], collapse=", "),"];"))
    # } else {
    # STANDARD SETUP
    line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == ni_statistic_code], collapse=", "),"];"))
    #}
    
    unprocessed_rows <- c(0)
    processed_rows <- c(0)
    
    # ==========================================================
    # FUNCTION: Decide whether a block should be output (MG)
    # ==========================================================
    should_output_block <- function(data_block) {
      # Convert VALUE to numeric safely
      data_block$VALUE <- suppressWarnings(as.numeric(data_block$VALUE))
      
      # Use only the main (percentage, non-LCI/UCI) statistic
      main_values <- data_block %>%
        filter(UNIT == "%", !grepl("LCI|UCI", STATISTIC)) %>%
        pull(VALUE)
      
      # If no main statistic exists → do not output
      if (length(main_values) == 0) return(FALSE)
      
      # True if ANY value ≥ 0.5%
      return(any(main_values >= 0.5, na.rm = TRUE))
    }
    
    # ==========================================================
    # FUNCTION: Decide whether a block should be output - END
    # ==========================================================
    
    for (i in 1:length(eq_codes_list_short)) {
      eq_group_short <- names(eq_codes_list_short)[i]
      eq_group_full <- mapping[[eq_group_short]] #replacing the line below (MG)
      #eq_group_full <- tolower(names(eq_codes_list_full)[i])
      # this could be used to output a vector of full names of eq groups in each dataset - useful
      # for data driven text later or could use a lookup on the html end to group eqcodes and show
      # the corresponding name based on selection - might be better the latter way
      # eq_group <- names(eq_codes_list)[i]
      df_name <- paste0(dataset_short,"_",tolower(eq_group_short))
      eq_group_values <- unlist(eq_codes_list_short[i])
      
      # Debug BEFORE any heavy operations 
      cat("LOOP CATEGORY: '", eq_group_full, "'\n", sep = "") 
      flush.console()
      
      data <- csv_data %>% 
        filter(EQGRP %in% eq_group_values) %>% 
        mutate(Equality.Groups = str_remove(Equality.Groups, ".*- "))
      
      #####################################################################  
      # Get the raw labels for THIS group only (MG)
      raw_labels <- unique(data$Equality.Groups)
     
      # Canonical ordering rules (MG)
      canonical_orders <- list(
        sex = c("Female", "Male"),
        ethnic = c(
          "White",
          "Irish traveller",
          "Roma",
          "Indian",
          "Chinese",
          "Filipino",
          "Pakistani",
          "Arab",
          "Other Asian",
          "Black African",
          "Black other",
          "Mixed",
          "Other"
        )
      )
      
      # Apply canonical order if present (MG)
      if (eq_group_short %in% names(canonical_orders)) {
        
        # Reorder using canonical order
        labels <- intersect(canonical_orders[[eq_group_short]], raw_labels)
        
        # Just in case a dataset is missing some expected labels:
        # append any unexpected ones at the end to avoid losing them
        missing <- setdiff(raw_labels, labels)
        labels <- c(labels, missing)
        
      } else {
        
        # Leave all other category orders untouched
        labels <- raw_labels
      }
      
      #####################################################################
      
      # -------------------------------------------------------------
      # DATA-DRIVEN SUPPRESSION: Only output if any value >= 0.5% (MG)
      # -------------------------------------------------------------
      if (!should_output_block(data)) {
        cat("SUPPRESSED CATEGORY (<0.5% rule): ", eq_group_full, "\n")
        next
      }
      
      # -------------------------------------------------------------
      # DATA-DRIVEN SUPPRESSION: END
      # -------------------------------------------------------------
      
      #eqgrp_order <- unique(as.list(data$EQGRP))
      #data$EQGRP <- factor(data$EQGRP,levels = eqgrp_order, ordered = TRUE)
      
      #get the statistic code which is in percentages and is not named lci or uci
      statistic_code <- unique(data$STATISTIC[data$UNIT== "%" & !grepl("LCI|UCI",data$STATISTIC)])
      
      processed_rows <- processed_rows + nrow(data)
      unprocessed_rows <- (nrow(csv_data) - nrow(ni_data)) - processed_rows
      
      if(nrow(data) == 0){
        next
      } else{
        
        # create category labels for current eq group
        # line below replaced (MG)
        # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_",eq_group_short,"_category_labels = [",paste(sQuote(unique(data$Equality.Groups)), collapse=", "),"];"))

        # Export reordered labels (MG)
        line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_",eq_group_short,"_category_labels = [",paste(sQuote(labels), collapse=", "),"];"))
        
        has_run <- FALSE
        # create data for each category in eq groups
        for (j in 1:length(unique(data$EQGRP))) {
          eq_group_value <- unique(data$EQGRP)[j]
          
          # if(extra_var == T) {
          #   # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)
          #   data_for_addition <- data[data$POVERTY == 2 &
          #                               data$STATISTIC == unique(data$STATISTIC)[1] &
          #                               data$EQGRP == eq_group_value, ]
          # } else {
          
          # STANDARD SETUP
          #teo wanted values to be rounded up without decimals
          data[ncol(data)] <- lapply(data[ncol(data)], as.numeric)
          
          data[ncol(data)] <- lapply(data[ncol(data)], as.character)
          
          data[ncol(data)] <- lapply(data[ncol(data)], 
                                     function(x) {
                                       x[x == "NA"] <- "null"
                                       return (x)
                                     } )
          
          data_for_addition <- data[data$STATISTIC ==  statistic_code &
                                      data$EQGRP == eq_group_value, ]
          #}
          
          #data_for_addition$VALUE[is.na(data_for_addition$VALUE)] <- "null"
          if (!has_run){
            # category <- eq_group_short
            
            
            # Build a pattern to find the correct block (MG)
            block_pattern <- paste0("(?i)^\\s*(\\[start\\])?\\s*(\\[b\\])?\\s*Section\\s*75\\s*category:?\\s*",eq_group_full)
            
            
            
            # Select the block for this category
            category_block <- blocks[
              sapply(blocks, function(b) {
                first_line <- strsplit(b, "\n")[[1]][1]
                grepl(block_pattern, first_line, perl = TRUE)
              })
            ][1]
            
            
            
            # Extract explanatory text 
            note_text <- extract_explanatory_text(category_block)
            
            # convert BBcode URL tags to HTML (MG)
            note_text <- gsub(
              "\\[url=([^\\]]+)\\]([^\\[]*?)\\[/url\\]",
              "<a href=\"\\1\" target=\"_blank\" rel=\"noopener noreferrer\">\\2</a>",
              note_text,
              perl = TRUE
            )
            
            
            # Only export if text exists 
            if (!is.na(note_text) && nzchar(note_text)) {
              
              # 1) Normalise text (safe)
              note_text <- gsub("\r?\n", " ", note_text)   # remove newlines
              note_text <- gsub("‘", "'", note_text)       # normalise curly quotes
              note_text <- gsub("’", "'", note_text)
              note_text <- trimws(note_text)
              
              # 2) restore markers to anchors (MG)
              note_text <- gsub("\\[\\[A_OPEN:([^\\]]+)\\]\\]", "\\1", note_text, perl = TRUE)
              note_text <- gsub("\\[\\[A_CLOSE\\]\\]", "</a>", note_text, perl = TRUE)
              
              # 3) Escape double quotes for embedding in JS (AFTER conversion)
              note_text <- gsub("\"", "\\\\\"", note_text)
              
              cat("DEBUG note_text after URL conversion 1:\n", note_text, "\n\n")
              
              # Export notes (MG)
              line_data <- append(
                line_data,
                paste0(
                  "export const ",
                  tolower(dataset_short), "_",
                  eq_group_short, "_section75_notes = [",
                  dQuote(note_text),
                  "];"
                )
              )
              
              
              
          }
            
            
            
            
            
            has_run <- TRUE
          }          
          
          line_data = append(line_data,paste0("export const ",tolower(dataset_short),"_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
          
          
          #create lci line data only if there are more than 1 statistic with unit percentage and is named lci
          if(length(unique(data$STATISTIC))>= 2 && unique(data$STATISTIC)[2] == "LCI"){
            data_for_addition <- data[data$STATISTIC ==  unique(data$STATISTIC)[2] &
                                        data$EQGRP == eq_group_value, ]
            
            line_data = append(line_data,paste0("export const ",tolower(dataset_short),"_lci_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
            
            
          } else {
            next
          }
          #create uci line data only if there are more than 1 statistic with unit percentage and is named uci
          if(length(unique(data$STATISTIC))>= 2 && unique(data$STATISTIC)[3] == "UCI"){
            data_for_addition <- data[data$STATISTIC ==  unique(data$STATISTIC)[3] &
                                        data$EQGRP == eq_group_value, ]
            
            line_data = append(line_data,paste0("export const ",tolower(dataset_short),"_uci_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
            
            
          } else {
            next
          }
          
        }
        
        # UNCOMMENT IF YOU WANT DF OUTPUT
        # data <- bind_rows(data, ni_data)
        
      }
      # UNCOMMENT IF YOU WANT LINE DATA INDIVIDUALLY OUTPUT RATHER THAN ALL IN ONE
      # assign(paste0(dataset_short,"_line_data"),line_data)
      
      
      # UNCOMMENT IF YOU WANT DF OUTPUT
      # assign(df_name, data)
      
      
      
    }
    dataset_short_names_lookup <- c(dataset_short_names_lookup,dataset_short)
    dataset_long_names_lookup <- c(dataset_long_names_lookup,dataset_long) 
    
    print(paste0("Of the ", (nrow(csv_data) - nrow(ni_data)), " records to be processed in ",
                 dataset_long,", ",(dataset_short),", ",processed_rows,
                 " have been processed. ", unprocessed_rows, " remain unprocessed."))
    all_chart_data <- append(all_chart_data,line_data)

    ################################################################################################################
    #section of the loop that runs when there are multiple measures for a single statistic    
    ################################################################################################################
  } else {
    # csv_data = read.csv(paste0("https://ws-data.nisra.gov.uk/public/api.restful/PxStat.Data.Cube_API.ReadDataset/",dataset_long,"/CSV/1.0/"))
    # 
    # csv_data$VALUE[is.na(csv_data$VALUE)] <- "null"
    #get a list of unique elements of the multiple measures
    unique_values <- unique(csv_data[[7]])
    
    for (value in unique_values){
      
      csv_data_temp <- csv_data[csv_data[[7]]==value,] #(MG) - suggestion from Copilot
      
      # Skip the 'all' pseudo-measure entirely (case-insensitive, trim spaces) (MG)
      measure_val_chr <- trimws(as.character(value))
      if (grepl("^(all|total|overall)$", measure_val_chr, ignore.case = TRUE)) {
        cat("SKIPPED MEASURE (aggregate): ", measure_val_chr, "\n")
        next
      }
      
      
      dataset_short_temp <- ifelse(grepl("^(c5|BDS)", dataset_short),
                                   paste0(dataset_short,value),
                                   paste0(str_sub(dataset_short,1,3),value))
      
      #dataset_short <- str_sub(dataset_short,1,3)
      #dataset_short_temp <- paste0(dataset_short,value)
      #dataset_short_names[[i]] <- c(dataset_short_names,dataset_short_temp)
      #backend data from dataportal
      metadata <- c("dataset" = dataset_short_temp,
                    "table_code" = dataset_long,
                    "years" = paste0(json_data$result$dimension$`TLIST(A1)`$category$index[1], " - ",
                                     json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)]),
                    "start_year" = json_data$result$dimension$`TLIST(A1)`$category$index[1],
                    "end_year" = json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)],
                    "geog_level" = "ni",
                    "dataset_url" = paste0("https://data.nisra.gov.uk/table/", json_data$result$extension$matrix),
                    # "last_updated" = format(substring(json_data$updated, 1, 10), format = "%a"),
                    "name" = json_data$result$extension$contact$name,
                    "id" = gsub("STATISTIC TLIST(A1) ", "",paste(json_data$result$id, collapse = " "), fixed = TRUE),
                    "email" = json_data$result$extension$contact$email,
                    "subject" = json_data$result$extension$subject$value,
                    "product" = json_data$result$extension$product$value,
                    "title" = json_data$result$label,
                    "note" = clean_note_text(json_data$result$note) # MG calls the function to clean up the note
      )
      
      # 1. Clean note (real newlines preserved) 
      clean_note <- clean_note_text(json_data$result$note)
      
      # 2. Escape newlines only AFTER extraction - replace \r and \n with additional escape character \\r and \\n
      metadata["note"] <- gsub("\\r", "\\\\r", metadata["note"])
      metadata["note"] <- gsub("\\n", "\\\\n", metadata["note"])
      
      
      # how_do_we_measure_match <- 
      #   regmatches(
      #     metadata["note"], 
      #     regexpr(
      #       "(?i)how do we measure this.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
      #       metadata["note"], perl=TRUE
      #     )
      #   )
      # 
      # how_do_we_measure <- 
      #   sub(
      #     "(?i).*how do we measure this.*?\\\\n",
      #     "",
      #     how_do_we_measure_match,
      #     perl = TRUE
      #   )
      
      further_information_match <- 
        regmatches(
          metadata["note"], 
          regexpr(
            "(?i)further information.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
            metadata["note"], perl=TRUE
          )
        )
      
      further_info <- 
        sub(
          "(?i).*further information.*?\\\\n",
          "",
          further_information_match,
          perl = TRUE
        )
      
      urlpattern <- "\\[url=([^]]+)\\](.*?)(?:\\[/url\\]|$)"
      
      further_infor <- gsub(urlpattern, "<a href='\\1'>\\2</a>", further_info, perl = TRUE)
      
      further_information <- gsub("\\[u\\](.*?)\\[/u\\]", "<u>\\1</u>", further_infor)
      
      source_url <- 
        str_match(
          metadata["note"],
          pattern = "(?i)(Source|Sources).*?\\[url=(.*?)\\]")[,3]
      
      source_name <- 
        str_match(
          metadata["note"],
          pattern = "(?i)(Source|Sources).*?\\[url=.*?\\](.*?)(?=\\[/url\\])")[,3]
      
      #when there are multiple measures,getting the title is done by getting the first half of the title from the backend json and the 
      #second section of the title that says which measure we are talking about from the csvdata (by looking up the unique values in 
      #the 7th column(used to create dataset short temp) to the extra measure name in 8th col)
      #title_head_temp <- names(csv_data_temp)[8]
      title_head <-  metadata["title"]
      title_ext <- unique(csv_data_temp[[8]])
      title <- paste0(title_head, sep = " - ",title_ext)
      dataset_long_dfs <- data.frame(MatrixCode= dataset_long)
      new_title <- append_census_from_matrix(title, dataset_long_dfs, measure_titles)
      
      line_data <- c()
      
      metadata_titles <- c(metadata_titles, new_title)
      metadata_long <- c(metadata_long, new_title)
      
      theme_head <-  metadata["subject"]
      theme_ext <- unique(csv_data_temp[[8]])
      theme <- paste0(theme_head, sep = " - ",theme_ext)
      
      theme_titles <- c(theme_titles, theme)
      
      # for (value in metadata_titles) {
      #   if (!(value %in% metadata_titles)){
      #     metadata_titles <- c(metadata_titles, metadata["title"])
      #   }}
      all_emails <- c(all_emails,metadata["email"])
      
      #regex for how do we measure this
      #note <- gsub("\\\\r\\\\n", "\r\n", metadata["note"])
      
      #Escape title_ext
      #escaped_title_ext <- gsub("([.?*+^$[\\]{}|()])", "\\\\\\1", title_ext, perl = TRUE)
      
      #extract under the title
      # pattern <- paste0(
      #   "(?i)",                   
      #   escaped_title_ext,        
      #   "(?:\r\n\\[/b\\]|\\[/b\\]\r\n)",  # allow either order (MG)
      #   "(.*?)",         
      #   "(?=\r\n\r\n|\\[b\\])"   
      # )
      
      # Convert escaped newlines back to real newlines 
      # note <- gsub("\\\\r\\\\n", "\n", metadata["note"]) 
      note <- clean_note
      
      # Escape measure name for regex 
      escaped_title_ext <- gsub("([.?*+^$[\\] {}|()])", "\\\\\\1", title_ext, perl = TRUE)
      
      
      # Pattern that matches the real structure 
      # pattern <- paste0( "(?is)","\\[b\\]\\s*How do we measure this\\?\\s*",  
      #            escaped_title_ext, 
      #            "\\s*\\[/b\\]\\s*", 
      #            "(.*?)","(?=\\n\\n|\\[b\\]|$)")
      
      # pattern <- paste0("(?is)","\\[b\\]\\s*How do we measure this\\?\\s*","\\n+\\s*",                                  # one or more blank lines
      #            escaped_title_ext,
      #            "\\s*\\n*\\s*\\[/b\\]\\s*",
      #            "(.*?)","(?=\\n\\n|\\[b\\]|$)")
      # 
      # matches <- regexec(pattern, note, perl = TRUE)
      # match_data <- regmatches(note, matches)
      # 
      # 
      # if (length(match_data[[1]]) >= 2) {
      #   how_do_we_measure <- trimws(match_data[[1]][2])
      # } else {
      #   # fallback logic
      #   # how_do_we_measure_match <- regmatches(
      #   #   metadata["note"], 
      #   #   regexpr(
      #   #     "(?i)how do we measure this.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
      #   #     metadata["note"], perl=TRUE
      #   #   )
      #   # )
      #   how_do_we_measure <- NA_character_
      # }
      
      # Pattern A - first measure under header
      pattern_first <- paste0("(?is)","\\[b\\]\\s*How do we measure this\\?\\s*\\n+\\s*", 
                              escaped_title_ext, "\\s*\\n*\\s*\\[/b\\]\\s*","(.*?)","(?=\\n\\n|\\[b\\]|$)") 
      
      # Pattern B - subsequent measures 
      pattern_other <- paste0("(?is)","\\[b\\]\\s*", 
                              escaped_title_ext, "\\s*\\[/b\\]\\s*","(.*?)","(?=\\n\\n|\\[b\\]|$)") 
      
      # Pattern C - multi-measure, header inside same block
      pattern_header_inside <- paste0("(?is)","\\[b\\].*?How do we measure this\\?.*?",
                                      escaped_title_ext,"\\s*\\[/b\\]\\s*","(.*?)","(?=\\n\\n|\\[b\\]|$)")
      
      # Pattern D — header inside same bold block (no measure name) 
      pattern_inline <- paste0( "(?is)","How do we measure this\\?\\s*\\[/b\\]\\s*","(.*?)","(?=\\n\\n|\\[b\\]|$)")
      
      
      # Try first-measure pattern A
      matches <- regexec(pattern_first, note, perl = TRUE) 
      match_data <- regmatches(note, matches) 
      
      if (length(match_data[[1]]) >= 2) { 
        how_do_we_measure <- trimws(match_data[[1]][2]) 
        
      } else { 
        
        # Try subsequent-measure pattern B
        matches <- regexec(pattern_other, note, perl = TRUE) 
        match_data <- regmatches(note, matches) 
        
        if (length(match_data[[1]]) >= 2) { 
          how_do_we_measure <- trimws(match_data[[1]][2]) 
          
        } else { 
          
          # Try pattern C
          matches <- regexec(pattern_header_inside, note, perl = TRUE) 
          match_data <- regmatches(note, matches)   
          
          if (length(match_data[[1]]) >= 2) { 
            how_do_we_measure <- trimws(match_data[[1]][2]) 
            
          } else { 
            
            # Try pattern D 
            matches <- regexec(pattern_inline, note, perl = TRUE) 
            match_data <- regmatches(note, matches)   
            
            if (length(match_data[[1]]) >= 2) { 
              how_do_we_measure <- trimws(match_data[[1]][2]) 
              
            } else { 
              
              how_do_we_measure <- NA_character_ 
            } # closes inner-most else (pattern D)
          } # closes else for pattern C
        } # closes else for pattern B
      } # closes the main else     
      
      
      how_do_we_measure <- sub("^\\[/b\\]", "", how_do_we_measure)
      how_do_we_measure <- trimws(how_do_we_measure)
      
      
      ni_data <- csv_data_temp %>% 
        filter(Equality.Groups == "Northern Ireland")
      
      #get the statistic code which is in percentages and is not named lci or uci
      ni_statistic_code <- unique(ni_data$STATISTIC[ni_data$UNIT== "%" & !grepl("LCI|UCI",ni_data$STATISTIC)])
      
      #teo wanted values to be rounded up without decimals
      ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], as.numeric)
      #ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], function(x) format(round_half_up(x,0)))
      ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], as.character)
      
      ni_data[ncol(ni_data)] <- lapply(ni_data[ncol(ni_data)], 
                                       function(x) {
                                         x[x == "NA"] <- "null"
                                         return (x)
                                       } )
      
      #get title
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_title = [",dQuote(title),"];"))
      
      # add how do we measure
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_how_do_we_measure = [",dQuote(how_do_we_measure),"];"))
      
      # add source name
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_source_name = [",dQuote(source_name),"];"))
      
      # add source url
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_source_url = [",dQuote(source_url),"];"))
      
      # add further information
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_further_information = [",dQuote(further_information),"];"))
      
      # get dataset metadata
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_metadata = {",paste(names(metadata), ":", dQuote(metadata), collapse=", "),"};"))
      
      # GET LINE CHART DATE LABELS
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_line_labels = [",paste(sQuote(unique(csv_data_temp$TLIST.A1.)), collapse=", "),"];"))
      
      # get dataset email
      #line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_email = [",dQuote(email),"];"))
      
      # get dataset department name
      #line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_dept_name = [",dQuote(find_department_name(email)),"];"))
      # THIS EXTRA_VAR IDEA WILL NEED DEVELOPED FURTHER AS WE WILL WANT TO PULL OUT 1 & 2 ON LIV_POV FOR EXAMPLE
      # if(extra_var == T) {
      #   # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)  
      #   line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == unique(ni_data$STATISTIC)[1] & ni_data$POVERTY == 2], collapse=", "),"];"))
      # } else {
      #   # STANDARD SETUP
      line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == ni_statistic_code], collapse=", "),"];"))
      #}
      
      unprocessed_rows <- c(0)
      processed_rows <- c(0)
      
      # ==========================================================
      # FUNCTION: Decide whether a block should be output (MG)
      # ==========================================================
      should_output_block <- function(data_block) {
        # Convert VALUE to numeric safely
        data_block$VALUE <- suppressWarnings(as.numeric(data_block$VALUE))
        
        # Use only the main (percentage, non-LCI/UCI) statistic
        main_values <- data_block %>%
          filter(UNIT == "%", !grepl("LCI|UCI", STATISTIC)) %>%
          pull(VALUE)
        
        # If no main statistic exists → do not output
        if (length(main_values) == 0) return(FALSE)
        
        # True if ANY value ≥ 0.5%
        return(any(main_values >= 0.5, na.rm = TRUE))
      }
      
      # ==========================================================
      # FUNCTION: Decide whether a block should be output - END
      # ==========================================================
      
      
      for (i in 1:length(eq_codes_list_short)) {
        eq_group_short <- names(eq_codes_list_short)[i]
        eq_group_full <- mapping[[eq_group_short]] #replacing the line below (MG)
        #eq_group_full <- tolower(names(eq_codes_list_full)[i])
        # this could be used to output a vector of full names of eq groups in each dataset - useful
        # for data driven text later or could use a lookup on the html end to group eqcodes and show
        # the corresponding name based on selection - might be better the latter way
        # eq_group <- names(eq_codes_list)[i]
        df_name <- paste0(dataset_short_temp,"_",tolower(eq_group_short))
        eq_group_values <- unlist(eq_codes_list_short[i])
        
        data <- csv_data_temp %>% 
          filter(EQGRP %in% eq_group_values) %>% 
          mutate(Equality.Groups = str_remove(Equality.Groups, ".*- "))
        
        
        #####################################################################  
        # Get the raw labels for THIS group only (MG)
        raw_labels <- unique(data$Equality.Groups)
        
        # Canonical ordering rules (MG)
        canonical_orders <- list(
          sex = c("Female", "Male"),
          ethnic = c(
            "White",
            "Irish traveller",
            "Roma",
            "Indian",
            "Chinese",
            "Filipino",
            "Pakistani",
            "Arab",
            "Other Asian",
            "Black African",
            "Black other",
            "Mixed",
            "Other"
          )
        )
        
        # Apply canonical order if present (MG)
        if (eq_group_short %in% names(canonical_orders)) {
          
          # Reorder using canonical order
          labels <- intersect(canonical_orders[[eq_group_short]], raw_labels)
          
          # Just in case a dataset is missing some expected labels:
          # append any unexpected ones at the end to avoid losing them
          missing <- setdiff(raw_labels, labels)
          labels <- c(labels, missing)
          
        } else {
          
          # Leave all other category orders untouched
          labels <- raw_labels
        }
        
        # --- NEW: build a label → EQGRP lookup table  ----------------------- (MG)
        lookup <- data %>%
          select(Equality.Groups, EQGRP) %>%
          distinct()
        
        # Join labels to their EQGRP codes (preserves canonical label order)
        ordered_eqgrp <- lookup$EQGRP[match(labels, lookup$Equality.Groups)]
        
        
        #####################################################################        
        
        # -------------------------------------------------------------
        # DATA-DRIVEN SUPPRESSION: Only output if any value >= 0.5% (MG)
        # -------------------------------------------------------------
        if (!should_output_block(data)) {
          cat("SUPPRESSED CATEGORY (<0.5% rule): ", eq_group_full, "\n")
          next
        }
        
        # -------------------------------------------------------------
        # DATA-DRIVEN SUPPRESSION: END
        # -------------------------------------------------------------
        
        #get the statistic code which is in percentages and is not named lci or uci
        statistic_code <- unique(data$STATISTIC[data$UNIT== "%" & !grepl("LCI|UCI",data$STATISTIC)])
        
        processed_rows <- processed_rows + nrow(data)
        unprocessed_rows <- (nrow(csv_data_temp) - nrow(ni_data)) - processed_rows
        
        if(nrow(data) == 0){
          next
        } else{
          
          # create category labels for current eq group
          # line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_",eq_group_short,"_category_labels = [",paste(sQuote(unique(data$Equality.Groups)), collapse=", "),"];"))
          # to replace the above line (MG)
          line_data <- append(line_data,paste0("export const ",tolower(dataset_short_temp),"_",eq_group_short,"_category_labels = [",paste(sQuote(labels), collapse=", "),"];"))
          
          has_run <- FALSE
          
          # create data for each category in eq groups (MG) updated to match data to labels
          for (j in seq_along(ordered_eqgrp)) {
            eq_group_value <- ordered_eqgrp[j]
            
            # if(extra_var == T) {
            #   # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)
            #   data_for_addition <- data[data$POVERTY == 2 &
            #                               data$STATISTIC == unique(data$STATISTIC)[1] &
            #                               data$EQGRP == eq_group_value, ]
            # } else {
            
            # STANDARD SETUP
            #teo wanted values to be rounded up without decimals
            data[ncol(data)] <- lapply(data[ncol(data)], as.numeric)
            
            data[ncol(data)] <- lapply(data[ncol(data)], as.character)
            
            data[ncol(data)] <- lapply(data[ncol(data)], 
                                       function(x) {
                                         x[x == "NA"] <- "null"
                                         return (x)
                                       } )
            
            data_for_addition <- data[data$STATISTIC ==  statistic_code &
                                        data$EQGRP == eq_group_value, ]
            #}
            
            #has run updates to true after the first run of the loop so that line data for the sec75 notes is only created once
            if (!has_run){
              # category <- eq_group_short
              
              
              # Build a pattern to find the correct block (MG)
              block_pattern <- paste0("(?i)^\\s*(\\[start\\])?\\s*(\\[b\\])?\\s*Section\\s*75\\s*category:?\\s*",eq_group_full)  
              
              # Select the block for this category
              category_block <- blocks[
                sapply(blocks, function(b) {
                  first_line <- strsplit(b, "\n")[[1]][1]
                  grepl(block_pattern, first_line, perl = TRUE)
                })
              ][1]
              
              
              # Extract explanatory text 
              note_text <- extract_explanatory_text(category_block)
              
              # convert BBcode URL tags to HTML (MG)
              note_text <- gsub(
                "\\[url=([^\\]]+)\\]([^\\[]*?)\\[/url\\]",
                "<a href=\"\\1\" target=\"_blank\" rel=\"noopener noreferrer\">\\2</a>",
                note_text,
                perl = TRUE
              )
              
              # Only export if text exists 
              if (!is.na(note_text) && nzchar(note_text)) {
                
                # normalise the extracted text
                note_text <- gsub("\r?\n", " ", note_text)   # remove newlines
                note_text <- gsub("‘", "'", note_text)       # normalise curly quotes
                note_text <- gsub("’", "'", note_text)

                # convert BBCode URLs to HTML <a> link (MG)
                note_text <- gsub(
                  "(https?://[^ ]+)([^<]+)</a>",
                  "<a1\\2</a>",
                  note_text,
                  perl = TRUE
                )

                note_text <- gsub("\"", "\\\\\"", note_text) # escape double quotes
                note_text <- trimws(note_text)
                
                cat("DEBUG note_text after URL conversion 2:\n", note_text, "\n\n")

                line_data <- append(
                  line_data,
                  paste0(
                    "export const ",
                    tolower(dataset_short_temp), "_",
                    eq_group_short,
                    "_section75_notes = [",
                    dQuote(note_text),
                    "];"
                  )
                )
              }
              
              
              
              
              has_run <- TRUE
            }
            #data_for_addition$VALUE[is.na(data_for_addition$VALUE)] <- "null"
            
            
            line_data = append(line_data,paste0("export const ",tolower(dataset_short_temp),"_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
            
            #create lci line data only if there are more than 1 statistic with unit percentage and is named lci
            if(length(unique(data$STATISTIC))>= 2 && unique(data$STATISTIC)[2] == "LCI"){
              data_for_addition <- data[data$STATISTIC ==  unique(data$STATISTIC)[2] &
                                          data$EQGRP == eq_group_value, ]
              
              line_data = append(line_data,paste0("export const ",tolower(dataset_short_temp),"_lci_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
              
              
            }
            else{
              next
            }
            #create uci line data only if there are more than 1 statistic with unit percentage and is named uci
            if(length(unique(data$STATISTIC))>= 2 && unique(data$STATISTIC)[3] == "UCI"){
              data_for_addition <- data[data$STATISTIC ==  unique(data$STATISTIC)[3] &
                                          data$EQGRP == eq_group_value, ]
              
              line_data = append(line_data,paste0("export const ",tolower(dataset_short_temp),"_uci_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
              
              
            }
            else{
              next
            }
            
          }
          # UNCOMMENT IF YOU WANT DF OUTPUT
          # data <- bind_rows(data, ni_data)
          
        }
        # UNCOMMENT IF YOU WANT LINE DATA INDIVIDUALLY OUTPUT RATHER THAN ALL IN ONE
        # assign(paste0(dataset_short,"_line_data"),line_data)
        
        
        # UNCOMMENT IF YOU WANT DF OUTPUT
        # assign(df_name, data)
        
        
        
      }
      dataset_short_names_lookup <- c(dataset_short_names_lookup,dataset_short_temp)
      dataset_long_names_lookup <- c(dataset_long_names_lookup,dataset_long)
      
      print(paste0("Of the ", (nrow(csv_data_temp) - nrow(ni_data)), " records to be processed in ",
                   dataset_long,", ",(dataset_short_temp),", ",processed_rows,
                   " have been processed. ", unprocessed_rows, " remain unprocessed."))
      all_chart_data <- append(all_chart_data,line_data)
    }
    
    
  }
  
  
  # csv_data = read.csv(paste0("https://ws-data.nisra.gov.uk/public/api.restful/PxStat.Data.Cube_API.ReadDataset/",dataset_long,"/CSV/1.0/"))
  # 
  # csv_data$VALUE[is.na(csv_data$VALUE)] <- "null"
  # 
  # metadata <- c("dataset" = dataset_short,
  #               "table_code" = dataset_long,
  #               "years" = paste0(json_data$result$dimension$`TLIST(A1)`$category$index[1], " - ",
  #                                json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)]),
  #               "start_year" = json_data$result$dimension$`TLIST(A1)`$category$index[1],
  #               "end_year" = json_data$result$dimension$`TLIST(A1)`$category$index[length(json_data$result$dimension$`TLIST(A1)`$category$index)],
  #               "geog_level" = "ni",
  #               "dataset_url" = paste0("https://data.nisra.gov.uk/table/", json_data$result$extension$matrix),
  #               # "last_updated" = format(substring(json_data$updated, 1, 10), format = "%a"),
  #               "name" = json_data$result$extension$contact$name,
  #               "id" = gsub("STATISTIC TLIST(A1) ", "",paste(json_data$result$id, collapse = " "), fixed = TRUE),
  #               "email" = json_data$result$extension$contact$email,
  #               "subject" = json_data$result$extension$subject$value,
  #               "product" = json_data$result$extension$product$value,
  #               "title" = json_data$result$label,
  #               "note" = json_data$result$note
  # )
  # 
  # # replace \r and \n with additional escape character \\r and \\n
  # metadata["note"] <- gsub("\\r", "\\\\r", metadata["note"])
  # metadata["note"] <- gsub("\\n", "\\\\n", metadata["note"])
  # 
  # how_do_we_measure_match <- 
  #   regmatches(
  #     metadata["note"], 
  #     regexpr(
  #       "(?i)how do we measure this.*?\\\\n(.*?\\.(?=[^\\.]*?\\[b\\]))",
  #       metadata["note"], perl=TRUE
  #       )
  #     )
  # 
  # how_do_we_measure <- 
  #   sub(
  #     "(?i).*how do we measure this.*?\\\\n",
  #     "",
  #     how_do_we_measure_match,
  #     perl = TRUE
  #   )
  # 
  # source_url <- 
  #   str_match(
  #     metadata["note"],
  #     pattern = "(?i)(Source|Sources).*?\\[url=(.*?)\\]")[,3]
  # 
  # source_name <- 
  #   str_match(
  #     metadata["note"],
  #     pattern = "(?i)(Source|Sources).*?\\[url=.*?\\](.*?)(?=\\[/url\\])")[,3]
  # 
  # metadata_titles <- c(metadata_titles, metadata["title"])
  # 
  # ni_data <- csv_data %>% 
  #   filter(Equality.Groups == "Northern Ireland")
  # 
  # line_data <- c()
  # 
  # # add how do we measure
  # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_how_do_we_measure = [",dQuote(how_do_we_measure),"];"))
  # 
  # # add source name
  # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_source_name = [",dQuote(source_name),"];"))
  # 
  # # add source url
  # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_source_url = [",dQuote(source_url),"];"))
  # 
  # # get dataset metadata
  # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_metadata = {",paste(names(metadata), ":", dQuote(metadata), collapse=", "),"};"))
  # 
  # # GET LINE CHART DATE LABELS
  # line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_line_labels = [",paste(sQuote(unique(csv_data$TLIST.A1.)), collapse=", "),"];"))
  # 
  # # THIS EXTRA_VAR IDEA WILL NEED DEVELOPED FURTHER AS WE WILL WANT TO PULL OUT 1 & 2 ON LIV_POV FOR EXAMPLE
  # if(extra_var == T) {
  #   # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)  
  #   line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == unique(ni_data$STATISTIC)[1] & ni_data$POVERTY == 2], collapse=", "),"];"))
  # } else {
  #   # STANDARD SETUP
  #   line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_ni_line_data = [",paste(ni_data$VALUE[ni_data$STATISTIC == unique(ni_data$STATISTIC)[1]], collapse=", "),"];"))
  # }
  # 
  # unprocessed_rows <- c(0)
  # processed_rows <- c(0)
  # 
  # for (i in 1:length(eq_codes_list_short)) {
  #   eq_group_short <- names(eq_codes_list_short)[i]
  #   # this could be used to output a vector of full names of eq groups in each dataset - useful
  #   # for data driven text later or could use a lookup on the html end to group eqcodes and show
  #   # the corresponding name based on selection - might be better the latter way
  #   # eq_group <- names(eq_codes_list)[i]
  #   df_name <- paste0(dataset_short,"_",tolower(eq_group_short))
  #   eq_group_values <- unlist(eq_codes_list_short[i])
  #   
  #   data <- csv_data %>% 
  #     filter(EQGRP %in% eq_group_values) %>% 
  #     mutate(Equality.Groups = str_remove(Equality.Groups, ".*- "))
  #   
  #   processed_rows <- processed_rows + nrow(data)
  #   unprocessed_rows <- (nrow(csv_data) - nrow(ni_data)) - processed_rows
  #   
  #   if(nrow(data) == 0){
  #     next
  #   } else{
  #     
  #     # create category labels for current eq group
  #     line_data <- append(line_data,paste0("export const ",tolower(dataset_short),"_",eq_group_short,"_category_labels = [",paste(sQuote(unique(data$Equality.Groups)), collapse=", "),"];"))
  #     
  #     # create data for each category in eq groups
  #     for (j in 1:length(unique(data$EQGRP))) {
  #       eq_group_value <- unique(data$EQGRP)[j]
  #       
  #       if(extra_var == T) {
  #         # SETUP FOR DATA WITH EXTRA VAR (POVERTY IN THIS CASE)
  #         data_for_addition <- data[data$POVERTY == 2 &
  #                                     data$STATISTIC == unique(data$STATISTIC)[1] &
  #                                     data$EQGRP == eq_group_value, ]
  #       } else {
  #         
  #         # STANDARD SETUP
  #         data_for_addition <- data[data$STATISTIC ==  unique(data$STATISTIC)[1] &
  #                                     data$EQGRP == eq_group_value, ]
  #       }
  #       
  #       #data_for_addition$VALUE[is.na(data_for_addition$VALUE)] <- "null"
  #       
  #       line_data = append(line_data,paste0("export const ",tolower(dataset_short),"_",eq_group_value,"_line_data = [",paste(data_for_addition$VALUE, collapse=", "),"];"))
  #     }
  #     # UNCOMMENT IF YOU WANT DF OUTPUT
  #     # data <- bind_rows(data, ni_data)
  #     
  #   }
  #   # UNCOMMENT IF YOU WANT LINE DATA INDIVIDUALLY OUTPUT RATHER THAN ALL IN ONE
  #   # assign(paste0(dataset_short,"_line_data"),line_data)
  #   
  #     
  #   # UNCOMMENT IF YOU WANT DF OUTPUT
  #   # assign(df_name, data)
  #   
  #   
  #   
  # }
  # print(paste0("Of the ", (nrow(csv_data) - nrow(ni_data)), " records to be processed in ",
  #              dataset_long,", ",processed_rows,
  #              " have been processed. ", unprocessed_rows, " remain unprocessed."))
  # all_chart_data <- append(all_chart_data,line_data)
  
}

# create lookup from dataset_short_names to dataset titles
measure_title_list <- as.list((metadata_titles))
names(measure_title_list) <- tolower(dataset_short_names_lookup)

measure_theme_list <- as.list((theme_titles))
names(measure_theme_list) <- tolower(dataset_short_names_lookup)

lookup_table_measure_title <- c()
lookup_table_measure_title <- paste0(
  "export const lookup_table_measure_title = {",
  paste(
    sapply(names(measure_title_list), function(name) {
      values <- paste0("'",measure_title_list[[name]],"'", collapse = ",")
      paste0(name, ": [", values, "]")
    }),
    collapse = ", "
  ),
  " };"
)

# create lookup from dataset_short_names to department

all_emails_list <- as.list((all_emails))
names(all_emails_list) <- tolower(dataset_short_names_lookup)

lookup_table_dept_name <- c()
lookup_table_dept_name <- paste0(
  "export const lookup_table_dept_name = {",
  paste(
    sapply(names(all_emails_list), function(name) {
      values <- paste0("'",find_department_name(all_emails_list[[name]]),"'", collapse = ",")
      paste0(name, ": [", values, "]")
    }),
    collapse = ", "
  ),
  " };"
)

dataset_short_to_long <- as.list(dataset_long_names_lookup)
names(dataset_short_to_long) <- tolower(dataset_short_names_lookup)

lookup_table_dataset_long <- c()
lookup_table_dataset_long <- paste0(
  "export const lookup_table_dataset_long = {",
  paste(
    sapply(names(dataset_short_to_long), function(name) {
      values <- paste0("'",dataset_short_to_long[[name]],"'", collapse = ",")
      paste0(name, ": [", values, "]")
    }),
    collapse = ", "
  ),
  " };"
)

#lookup_table_dataset_long <- "export const lookup_table_dataset_long = {incd_1: ['INCDEPINEQEQ'],incd_2: ['INCDEPINEQEQ'], artc: ['ARTCULEQ'], spor: ['SPORTSEQ'], walk: ['WALKCYCEQ'], pubt: ['PUBTRANSEQ'], self: ['SELFEFFEQ'], lone: ['LONEEQ'], comr: ['COMRELEQ'], refw: ['REFWELEQ'], prej: ['PREJUDEQ'], hsec: ['HSECIGEQ'], hssm: ['HSSMOKEQ'], hsge_1: ['HSGENHEQ'],hsge_2: ['HSGENHEQ'], hsns: ['HSNSMOKEQ'] };"

all_chart_data <- append(all_chart_data, c(lookup_table_eq_code, lookup_table_display_grp, lookup_table_measure_title, lookup_table_dataset_long,lookup_table_dept_name))

write.table(all_chart_data,
            # for later when you want to name based on the latest data year
            # file=paste0("data_", max(unique(df_meta_data$end_year)), ".js"),
            file=paste0("data.js"),
            row.names = FALSE,
            col.names = FALSE,
            quote = FALSE)

# Read the file into R as a character vector (MG)
lines <- readLines("data.js", warn = FALSE)
# Replace all occurrences of "NA" with "null" (MG)
#lines <- gsub('"NA"', "null", lines)
#lines <- gsub("NA", "null", lines)

#-------------------------------------------------------------------------------------------
#(MG) - lines above replaced with lines below as the above line was changing the table_name
# Convert NA → null ONLY inside line_data exports
is_line_data <- grepl("_line_data\\s*=\\s*\\[", lines)

# 1. Convert "NA" (quoted) safely
lines[is_line_data] <- gsub('"NA"', "null", lines[is_line_data])

# 2. Convert bare NA (unquoted) safely
lines[is_line_data] <- gsub("\\bNA\\b", "null", lines[is_line_data])
#-------------------------------------------------------------------------------------------


# Replace all occurances of [/b] which appear at the start of any of the quotations (MG)
lines <- gsub('\\["\\[/b\\]', '["', lines)

# Remove [b] and [/b] wherever it appears (MG)
lines <- gsub('\\[b\\]', '', lines)
lines <- gsub('\\[/b\\]', '', lines)

# Write the modified text back to the file (MG)
writeLines(lines, "data.js")

# ************************************************
# remove the 'All measures' lines (MG)
# Read the file
contents <- readLines("data.js")

# Remove lines starting with any of the three patterns (MG) updated to remove all references to 'all' tables
#filtered <- contents[!grepl("^export const (c501all|c502all|c503all)", contents)]
filtered <- contents[!grepl("^export const c[0-9]{3}all", contents)]

# Remove lookup-table entries like "    c504all: [...]" (MG)
#filtered <- filtered[!grepl("^\\s*c[0-9]{3}all\\s*:", filtered)]
filtered <- gsub("\\bc[0-9]{3}all\\s*:\\s*\\[[^]]*\\],?", "", filtered)

# Clean up leftover commas
filtered <- gsub(",\\s*,", ",", filtered)
filtered <- gsub(",\\s*}", "}", filtered)

# Remove specific tables where all the data has less than 0.5% (MG)
# specifically for main language
#specific_tables_to_remove <- c("c5044", "c5045", "c5046", "c5047", "c5048", "c5049")
#specific_tables_to_remove <- c("c5044", "c5045", "c5046", "c5047", "c5049")
# specific_tables_to_remove <- c("c5044", "c5045", "c5046", "c5047", "c5049")
# pattern_specific <- paste0("^export const (", paste(specific_tables_to_remove, collapse="|"), ")")
# 
# pattern_specific <- paste0("\\b(", paste(specific_tables_to_remove, collapse="|"), ")\\s*:\\s*\\[[^]]*\\],?")
# filtered <- gsub(pattern_specific, "", filtered)
# 
# # Write the cleaned contents back
# writeLines(filtered, "data.js")

# ************************************************
# remove sections of lines containing references to 'all' (MG) - updated to remove only 'all' table references

lines <- readLines("data.js")

# 1) Remove any full exports that start with c####all (e.g., c5049all_metadata, c5049all_EQxxx_line_data, etc.)
# Supports 3 or 4 digits after 'c' — adjust {3,4} to {4} if always four digits.
lines <- lines[!grepl("^\\s*export const c[0-9]{3,4}all\\b", lines)]

# 2) Remove c####all: [...] entries inside lookup objects (single-line object literals)
# If your arrays can contain more complex content, use the more general [^\\]]* version.
pattern_all_entry <- "c[0-9]{3,4}all:\\s*\\[[^\\]]*\\],?"
strip_all_entries <- function(x) gsub(pattern_all_entry, "", x)

lines <- ifelse(
  grepl("^export const lookup_table_measure_title", lines),
  strip_all_entries(lines),
  lines
)

lines <- ifelse(
  grepl("^export const lookup_table_dataset_long", lines),
  strip_all_entries(lines),
  lines
)

lines <- ifelse(
  grepl("^export const lookup_table_dept_name", lines),
  strip_all_entries(lines),
  lines
)

writeLines(lines, "data.js")


# ************************************************

measure_group_lookup <- data.frame(`Measure Name` = unlist(measure_title_list), 
                                   stringsAsFactors = FALSE, check.names = FALSE)
                                      
title_list <- unlist(measure_title_list, use.names = FALSE)
theme_list <- unlist(measure_theme_list, use.names = FALSE)
df <- data.frame(title = title_list, long=dataset_long_names_lookup)

# Options removed from the list below (MG)
# "Economic activity - All",
# "Industry of employment - All",
# "Hours worked - All",

measure_group_pairs <- data.frame(
  Measure_Name = title_list,
  "Long.Name"= dataset_long_names_lookup,
  stringsAsFactors = FALSE
)

measure_group_pairs <- left_join(measure_group_pairs, associated_themes_df, by = "Long.Name")

df <- data.frame(
  Code = names(measure_title_list),
  Measure_Name = unlist(measure_title_list),
  stringsAsFactors = FALSE
)

# measure_group_pairs$Group <- sub("-.*", "", measure_group_pairs$Group)

# # Step 1: Create a named vector or dataframe of measure-group pairs
# measure_group_pairs <- data.frame(
#   Measure_Name = c(
#     "Students Achieving Regulated Qualifications at Level 3 in FE Colleges",
#     "Students Achieving Regulated Qualifications at Level 2 in FE Colleges",
#     "Primary, Post Primary and Special Schools - Free School Meal Entitled Pupils",
#     "Primary, Post Primary and Special Schools - Special Educational Needs pupils with a statement",
#     "Primary, Post Primary and Special Schools - Special Educational Needs pupils without a statement",
#     "Primary, Post Primary and Special Schools - Total Enrolment",
#     "Qualifications of School Leavers - At least 3 A-levels at grades A*-C (incl. equivalent qualifications)",
#     "Qualifications of School Leavers - At least 3 A-levels at grades A*-E (incl. equivalent qualifications)",
#     "Qualifications of School Leavers - At least 2 A-levels at grades A*-E (incl. equivalent qualifications)",
#     "Qualifications of School Leavers - At least 5 GCSEs at grades A*-C (incl. equivalent qualifications)",
#     "Qualifications of School Leavers - At least 5 GCSEs at grades A*-C (incl. equivalent qualifications) including GCSE English and maths",
#     "Qualifications of School Leavers - Total Leavers",
#     "Smoking",
#     "Never Smoked",
#     "Use of E-Cigarettes",
#     "General Health - Very good/good",
#     "General Health - Bad/very bad",
#     "Asylum seekers allowed in Northern Ireland",
#     "Community Relations",
#     "Culture and traditions of people from different minority ethnic groups",
#     "Encourage members of minority ethnic communities to participate in public life",
#     "Feeling Respected",
#     "Public bodies take into account the needs of minority ethnic communities",
#     "Racial prejudice in Northern Ireland",
#     "Refugee Welcome",
#     "Refugees contribute to society",
#     "Respected Cultural Identity",
#     "Self-reported prejudice against minority ethnic communities",
#     "Shared Community",
#     "Arts and Cultural Activities Participation",
#     "Sports and Physical Activity",
#     "Safe Towns and City Centres",
#     "Usual resident population",
#     "Economic activity - Economically active: In employment (including full-time students)",
#     "Economic activity - Economically active: Unemployed (including full-time students)",
#     "Economic activity - Economically inactive",
#     "Hours worked - Part-time: 15 hours or less worked per week",
#     "Hours worked - Part-time: 16-30 hours worked per week",
#     "Hours worked - Full-time: 31-48 hours worked per week",
#     "Hours worked - Full-time: 49+ hours worked per week",
#     "Industry of employment - A, B, D, E Agriculture, energy and water",
#     "Industry of employment - C Manufacturing",
#     "Industry of employment - F Construction",
#     "Industry of employment - G, I Distribution, hotels and restaurants",
#     "Industry of employment - H, J Transport and communication",
#     "Industry of employment - K, L, M, N Financial, Real Estate, Professional and Administrative activities",
#     "Industry of employment - O, P, Q Public administration, education and health",
#     "Industry of employment - R, S, T, U Other",
#     "Income Deprivation and Inequality - Living in relative poverty",
#     "Income Deprivation and Inequality - Living in absolute poverty",
#     "Loneliness",
#     "Low Self-Efficacy",
#     "Public Transport Use",
#     "Walking or Cycling (Active Travel)"
#   ),
#   Group = c(
#     rep("Achievements", 2),
#     rep("All schools", 4),
#     rep("Qualifications", 6),
#     rep("Smoking", 3),
#     rep("General health", 2),
#     rep("Community relations", 12),
#     rep("Culture, arts, heritage and sport", 2),
#     "Safe Towns and City Centres",
#     rep("Census 2021", 16),
#     rep("Poverty", 2),
#     "Loneliness",
#     "Low Self-Efficacy",
#     "Public Transport Use",
#     "Walking or Cycling (Active Travel)"
#   ),
#   stringsAsFactors = FALSE, check.names = FALSE
# )

merged_df <- merge(df, measure_group_pairs, by = "Measure_Name", all.x = TRUE)
merged_df$Nested <- ave(merged_df$`Associated Theme`, merged_df$`Associated Theme`, FUN = function(x) length(x) > 1)

# Save lookup table as a csv
jsonlite::write_json(merged_df, 
                     "measure_group_lookup.json", 
                     pretty = TRUE)


# ########################################################################################################
