library(openxlsx)
library(dplyr)
library(tidyr)
library(ggplot2)


alerts_raw <- read.xlsx("alerts.xlsx")

parse_dt <- function(x) {
  x <- as.character(x)
  x[x %in% c("NULL", "", "NA")] <- NA
  x <- gsub("T", " ", x, fixed = TRUE)      
  x <- sub("\\.\\d+$", "", x)               
  fmts <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d")
  out <- as.POSIXct(NA, tz = "UTC"); out <- rep(out, length(x))
  matched <- rep(FALSE, length(x))
  for (f in fmts) {
    tmp <- as.POSIXct(x, format = f, tz = "UTC")
    take <- !matched & !is.na(tmp)
    out[take] <- tmp[take]; matched[take] <- TRUE
  }
  out
}

#Cleanign the data set 
alerts1 <- alerts_raw %>%
  rename_with(~ {
    x <- tolower(.x)
    x <- gsub("[^a-z0-9]+", "_", x)
    gsub("_+", "_", x)
  }) %>%
  select(-matches("^unnamed", ignore.case = TRUE), -matches("^x\\d+$"))

if ("datecreated" %in% names(alerts1) && !("date_created" %in% names(alerts1))) alerts1 <- rename(alerts1, date_created = datecreated)
if ("dateclosed"  %in% names(alerts1) && !("date_closed"  %in% names(alerts1))) alerts1 <- rename(alerts1, date_closed  = dateclosed)
if ("caseopen"    %in% names(alerts1) && !("case_open"    %in% names(alerts1))) alerts1 <- rename(alerts1, case_open    = caseopen)
if ("caseclosed"  %in% names(alerts1) && !("case_closed"  %in% names(alerts1))) alerts1 <- rename(alerts1, case_closed  = caseclosed)
if ("casereported"%in% names(alerts1) && !("case_reported"%in% names(alerts1))) alerts1 <- rename(alerts1, case_reported = casereported)
if ("alertstate"  %in% names(alerts1) && !("alert_state"  %in% names(alerts1))) alerts1 <- rename(alerts1, alert_state  = alertstate)
if ("alerttype"   %in% names(alerts1) && !("alert_type"   %in% names(alerts1))) alerts1 <- rename(alerts1, alert_type   = alerttype)
if ("int_id"      %in% names(alerts1) && !("intid"        %in% names(alerts1))) alerts1 <- rename(alerts1, intid        = int_id)



alerts_clean <- alerts1 %>%
  mutate(
    across(where(is.character), ~ {
      y <- trimws(.)
      y[y %in% c("NULL", "", "NA")] <- NA
      y
    })
  ) %>%
  mutate(
    across(any_of(c("date_created",
                    "date_closed",
                    "case_open",
                    "case_closed",
                    "case_reported")), 
           parse_dt)
  ) %>%
  mutate(
    type = tolower(type),
    type = case_when(
      is.na(type) ~ NA_character_,
      grepl("^pb$", type) ~ "pb",
      grepl("lc", type) ~ "lcfi",  
      TRUE ~ NA_character_
    ),
    alert_state = trimws(alert_state),
    alert_state_bucket = case_when(
      grepl("not suspicious", alert_state, ignore.case = TRUE) ~ "Closed - Not Suspicious",
      grepl("not investigated", alert_state, ignore.case = TRUE) ~ "Closed - Not Investigated",
      grepl("processed externally", alert_state, ignore.case = TRUE) ~ "Closed - Processed externally",
      grepl("under investigation", alert_state, ignore.case = TRUE) ~ "Under Investigation",
      grepl("assigned", alert_state, ignore.case = TRUE) ~ "Assigned to Investigate",
      grepl("unassigned", alert_state, ignore.case = TRUE) ~ "Unassigned",
      grepl("data created", alert_state, ignore.case = TRUE) ~ "Data Created",
      TRUE ~ alert_state
    )
  ) %>%
  
  mutate(
    is_case_opened  = !is.na(case_open),
    is_case_closed  = !is.na(case_closed),
    is_alert_closed_firstline = !is.na(date_closed),
    case_duration_hours = as.numeric(difftime(case_closed, case_open, units = "hours")),
    v_case_closed_before_open     = ifelse(is_case_closed & is_case_opened & case_closed < case_open, TRUE, FALSE),
    v_alert_closed_before_created = ifelse(!is.na(date_closed) & !is.na(date_created) & date_closed < date_created, TRUE, FALSE)
  )


key_cols <- intersect(c("intid","alert_type","date_created"), names(alerts_clean))
if (length(key_cols) == 0) key_cols <- intersect("intid", names(alerts_clean))

alerts_clean <- alerts_clean %>%
  mutate(.dup_key = do.call(paste, c(across(all_of(key_cols)), sep = "||"))) %>%
  group_by(.dup_key) %>%
  mutate(.dup_count = n(),
         .keep_rank = dplyr::row_number(dplyr::desc(!is.na(date_created)))) %>%
  ungroup()

dups_rows <- alerts_clean %>% filter(.dup_count > 1)
alerts_clean <- alerts_clean %>% filter(.keep_rank == 1) %>%
  select(-.dup_key, -.$.dup_count, -.keep_rank)


print(dim(alerts_clean))
print(
  alerts_clean %>%
    summarise(
      case_closed_before_open     = sum(v_case_closed_before_open, na.rm = TRUE),
      alert_closed_before_created = sum(v_alert_closed_before_created, na.rm = TRUE)
    )
)

View(alerts_clean)

#Graphs
funnel_df <- data.frame(
  stage = c("Total alerts","Closed by 1st line","Cases opened","Cases closed"),
  value = c(
    nrow(alerts_clean),
    sum(!is.na(alerts_clean$date_closed)),
    sum(!is.na(alerts_clean$case_open)),
    sum(!is.na(alerts_clean$case_closed))
  ),
  stringsAsFactors = FALSE
)
funnel_df$stage <- factor(funnel_df$stage, levels = funnel_df$stage[order(-funnel_df$value)])


ggplot(funnel_df, aes(x = reorder(stage, -value), y = value)) +
  geom_col() +
  geom_text(aes(label = scales::comma(value)), vjust = -0.3) +
  labs(title = "Alert Investigation Funnel", x = NULL, y = "Count") +
  theme_minimal(base_size = 12)


pep_df <- alerts_clean %>%
  mutate(pep = ifelse(is.na(pep), "Unknown", pep)) %>%
  count(type, pep, name = "n")

ggplot(pep_df, aes(type, n, fill = pep)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "PEP Share by Business Type", x = NULL, y = "Share") +
  theme_minimal(base_size = 12)


#Excel file output 
openxlsx::write.xlsx(alerts_clean, file = "alerts_clean2.xlsx")

