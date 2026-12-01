
#  R Programming for Business : US banking complaints (CFPB)
#  Group : Cheikh, Barbara, Edna, Tayla  |  Due : 30/10/2026
#
#  Research question : Why have complaints from US banking customers
#  almost tripled since 2023, and which actors, products and issues
#  concentrate dissatisfaction and monetary relief ?
#
#  Script outline
#    0. Packages and paths
#    1. Import
#    2. Cleaning and derived variables
#    3. Helper functions
#    4. SQ1 Trend           5. SQ2 Issues
#    6. SQ3 Actors          7. SQ4 Geography
#    8. Export (tables + key figures)
#
#  Outputs : results/ folder (CSV tables + key_figures.txt)
#            charts/  folder (PNG)




# 0. Packages and paths 
# install.packages(c("data.table", "ggplot2", "scales"))  
library(data.table)
library(ggplot2)
library(scales)

path <- "~/TBS/Projects/Study OS — MSc AI & Business Analytics/02_Projets/R Programming for Business - Groupe/Datasets/B_CFPB_Plaintes_Banque_USA/"
dir_res    <- paste0(path, "results/")
dir_charts <- paste0(path, "charts/")
dir.create(dir_res,    showWarnings = FALSE)
dir.create(dir_charts, showWarnings = FALSE)


# ---- 1. Import -------------------------------------------------------
cfpb   <- fread(paste0(path, "cfpb_complaints_checking_creditcard_2023-2026.csv"))
census <- fread(paste0(path, "census_state_population_2020-2025.csv"))
stopifnot(nrow(cfpb) == 507777, uniqueN(cfpb$`Complaint ID`) == nrow(cfpb))  # no duplicates


# ---- 2. Cleaning and derived variables -------------------------------
# 2.1 Empty values
cfpb[State == "", State := NA]                                      # 3,482 empty states
cfpb[`Company public response` == "", `Company public response` := "Not provided"]

# 2.2 Company names : upper case, trimmed spaces, Chime duplicate merged
cfpb[, Company := toupper(trimws(Company))]
cfpb[Company == "CHIME INC.", Company := "CHIME FINANCIAL INC"]

# 2.3 Time : year, quarter, day of year, delay before forwarding to the company
cfpb[, `:=`(year        = year(`Date received`),
            quarter     = paste0(year(`Date received`), "-Q", quarter(`Date received`)),
            day_of_year = yday(`Date received`),
            delay_days  = as.integer(`Date sent to company` - `Date received`))]
end_date <- max(cfpb$`Date received`)    # 24/09/2026 : 2026 is incomplete
cut_day  <- yday(end_date)               # used to compare years over the same period

# 2.4 Monetary relief : TRUE / FALSE, NA when the outcome is unknown
#     (In progress, Untimely response) -> rate computed on known outcomes only
cfpb[, monetary_relief := fcase(
  `Company response to consumer` == "Closed with monetary relief", TRUE,
  `Company response to consumer` %in% c("Closed with explanation",
                                        "Closed with non-monetary relief"), FALSE)]

# 2.5 Actor type (groups the 1,145 companies ; the order of the tests matters)
cfpb[, actor_type := fcase(
  grepl("EQUIFAX|EXPERIAN|TRANSUNION", Company),
    "Credit bureau",
  grepl("CHIME|BLOCK, INC|SOFI|PAYPAL|ROBINHOOD|DAVE OPERATING|MONEYLION|CREDIT KARMA|AFFIRM|KLARNA|NETSPEND|EARLY WARNING|DBA CURRENT", Company),
    "Fintech",
  grepl("SYNCHRONY|AMERICAN EXPRESS|DISCOVER|BREAD|BARCLAYS|ATLANTICUS|CONTINENTAL FINANCE", Company),
    "Card issuer",
  grepl("JPMORGAN|CAPITAL ONE|WELLS FARGO|BANK OF AMERICA|CITIBANK|U.S. BANCORP|GOLDMAN|TD BANK|TRUIST|PNC", Company),
    "Large bank",
  grepl("CREDIT UNION|UNITED SERVICES AUTOMOBILE|CITIZENS FINANCIAL|ALLY FINANCIAL|BMO|HUNTINGTON|FIFTH THIRD|REGIONS FINANCIAL|KEYCORP|M&T BANK|SANTANDER|FIRST NATIONAL BANK OF OMAHA|COMERICA|SYNOVUS|WEBSTER|AXOS|HSBC", Company),
    "Regional bank / credit union",
  default = "Other")]

# 2.6 State population (2025 census) : abbreviation -> name -> population
state_table <- data.table(State = c(state.abb, "DC"),
                          NAME  = c(state.name, "District of Columbia"))
pop <- census[NAME %in% state_table$NAME, .(NAME, pop2025 = POPESTIMATE2025)]
stopifnot(nrow(pop) == 51)
cfpb <- merge(cfpb, state_table, by = "State", all.x = TRUE)   # all.x : keep every complaint
cfpb <- merge(cfpb, pop,         by = "NAME",  all.x = TRUE)
# 4,955 rows without population (empty states + territories) : kept, excluded only from per-capita rates

# 2.7 Cleaning checks
checks <- data.table(
  indicator = c("Complaints", "Distinct companies", "Period start", "Period end",
                "Rows without population", "Known outcome", "Overall monetary relief rate (%)",
                "Forwarded the same day (%)"),
  value = c(nrow(cfpb), uniqueN(cfpb$Company), format(min(cfpb$`Date received`)), format(end_date),
            sum(is.na(cfpb$pop2025)), sum(!is.na(cfpb$monetary_relief)),
            round(mean(cfpb$monetary_relief, na.rm = TRUE) * 100, 1),
            round(mean(cfpb$delay_days == 0) * 100, 1)))
print(checks)
fwrite(cfpb, paste0(path, "cfpb_clean.csv"))


# ---- 3. Helper functions ---------------------------------------------
pct <- function(x, total) round(x / total * 100, 1)

# complaints + monetary relief rate for any grouping
summarise_by <- function(d, group) {
  d[, .(complaints = .N,
        relief_rate = round(mean(monetary_relief, na.rm = TRUE) * 100, 1)),
    by = group][order(-complaints)]
}

# change 2023 -> 2025 and share of the total increase explained by each group
increase_by <- function(group) {
  t <- dcast(cfpb[year %in% c(2023, 2025), .N, by = c("year", group)],
             as.formula(paste(group, "~ year")), value.var = "N", fill = 0)
  setnames(t, c("2023", "2025"), c("n2023", "n2025"))
  t[, `:=`(change = n2025 - n2023,
           change_pct = round((n2025 / n2023 - 1) * 100, 1))]
  t[, share_of_increase_pct := pct(change, sum(change))][order(-change)]
}

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title = element_text(face = "bold"), plot.title.position = "plot",
                  panel.grid.minor = element_blank()))
blue <- "#1F4E79"; red <- "#C0392B"

# reusable horizontal bar chart
bars <- function(d, x, y, title, subtitle = NULL, colour = blue, label = NULL) {
  g <- ggplot(d, aes(reorder(.data[[x]], .data[[y]]), .data[[y]])) +
    geom_col(fill = colour) + coord_flip() +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.15))) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL)
  if (!is.null(label)) g <- g + geom_text(aes(label = .data[[label]]), hjust = -0.1, size = 3.5)
  g
}
# shows the chart in the Plots pane AND saves it as PNG in charts/
save_chart <- function(g, name, h = 5.5) {
  print(g)
  ggsave(paste0(dir_charts, name, ".png"), g, width = 9, height = h, dpi = 150, bg = "white")
}


# ---- 4. SQ1 TREND : how do complaints evolve and where is the increase ? ----
by_quarter <- cfpb[, .N, by = quarter][order(quarter)]
by_quarter[, complete := quarter != "2026-Q3"]

by_year <- cfpb[, .(full_year = .N,
                    same_period = sum(day_of_year <= cut_day)), by = year][order(year)]
by_year[, same_period_change_pct := round((same_period / shift(same_period) - 1) * 100, 1)]
# same_period = 1 January -> 24 September of each year (2026 included)

increase_actor   <- increase_by("actor_type")
increase_product <- increase_by("Product")
increase_issue   <- increase_by("Issue")[1:10]

save_chart(ggplot(by_quarter, aes(quarter, N, group = 1)) +
             geom_line(color = blue, linewidth = 1) +
             geom_point(aes(color = complete), size = 3) +
             scale_color_manual(values = c(`TRUE` = blue, `FALSE` = red), guide = "none") +
             scale_y_continuous(labels = label_comma(), limits = c(0, NA)) +
             labs(title = "Complaints per quarter (2023-2026)",
                  subtitle = "Red point : 2026-Q3 incomplete (data up to 24/09/2026)", x = NULL, y = NULL) +
             theme(axis.text.x = element_text(angle = 45, hjust = 1)),
           "01_trend_by_quarter")

save_chart(bars(increase_actor, "actor_type", "change",
                "Where does the increase come from ? Change 2023 -> 2025 by actor type",
                "Label : share of the total increase (%)", label = "share_of_increase_pct"),
           "02_increase_by_actor")

save_chart(bars(increase_issue, "Issue", "change",
                "Fastest-growing issues (2023 -> 2025)", "Label : change in %", colour = red,
                label = "change_pct"),
           "03_increase_by_issue", h = 6)


# ---- 5. SQ2 ISSUES : which issues and which products ? --------------
top_issues      <- cfpb[, .N, by = Issue][order(-N)][1:10][, share_pct := pct(N, nrow(cfpb))]
product_by_year <- cfpb[, .N, by = .(year, Product)][order(year, -N)]
product_issue   <- cfpb[, .N, by = .(Product, Issue)][, share_of_product_pct := pct(N, sum(N)), by = Product][order(Product, -N)][, .SD[1:5], by = Product]

save_chart(bars(top_issues, "Issue", "N", "Top 10 complaint issues (2023-2026)",
                "Label : share of all complaints (%)", label = "share_pct"),
           "04_top_issues", h = 6)

save_chart(ggplot(product_by_year, aes(factor(year), N, fill = Product)) +
             geom_col() +
             scale_fill_manual(values = c(blue, red)) +
             scale_y_continuous(labels = label_comma()) +
             labs(title = "Complaints per year and product", subtitle = "2026 : up to 24/09",
                  x = NULL, y = NULL, fill = NULL) +
             theme(legend.position = "bottom"),
           "05_product_by_year")


# ---- 6. SQ3 ACTORS : who receives the most, who pays relief most often ? ----
by_actor   <- summarise_by(cfpb, "actor_type")[, share_pct := pct(complaints, nrow(cfpb))]
by_company <- summarise_by(cfpb, "Company")[complaints > 5000]
by_company <- merge(by_company, unique(cfpb[, .(Company, actor_type)]), by = "Company")[order(-complaints)]
relief_by_product <- summarise_by(cfpb, "Product")
relief_by_issue   <- summarise_by(cfpb, "Issue")[complaints > 5000][order(-relief_rate)]

save_chart(bars(by_actor, "actor_type", "complaints", "Complaints by actor type (2023-2026)",
                "Label : share of all complaints (%)", label = "share_pct"),
           "06_complaints_by_actor")

save_chart(bars(by_actor, "actor_type", "relief_rate",
                "Monetary relief rate by actor type (%)",
                "Among complaints with a known outcome", colour = red, label = "relief_rate"),
           "07_relief_by_actor")

save_chart(bars(by_company[1:15], "Company", "complaints", "Top 15 companies by number of complaints",
                "Label : monetary relief rate (%)", label = "relief_rate"),
           "08_top_companies", h = 6.5)


# ---- 7. SQ4 GEOGRAPHY : which states, relative to population ? ------
# 2025 = most recent complete year
by_state <- cfpb[year == 2025 & !is.na(pop2025),
                 .(complaints = .N, pop2025 = pop2025[1]), by = .(NAME, State)]
by_state[, rate_per_100k := round(complaints / pop2025 * 1e5, 1)]
setorder(by_state, -rate_per_100k)

save_chart(bars(by_state[1:15], "NAME", "rate_per_100k",
                "Complaints per 100,000 inhabitants : top 15 states (2025)",
                "DC : small population, interpret with caution", colour = red,
                label = "rate_per_100k"),
           "09_rate_by_state", h = 6)


# ---- 8. Export : tables and key figures ------------------------------
tables <- list("00_cleaning_checks" = checks, "01_by_quarter" = by_quarter, "02_by_year" = by_year,
               "03_increase_by_actor" = increase_actor, "04_increase_by_product" = increase_product,
               "05_increase_by_issue" = increase_issue, "06_top_issues" = top_issues,
               "07_product_by_year" = product_by_year, "08_product_x_issue" = product_issue,
               "09_by_actor_type" = by_actor, "10_by_company" = by_company,
               "11_relief_by_product" = relief_by_product, "12_relief_by_issue" = relief_by_issue,
               "13_by_state_2025" = by_state)
for (n in names(tables)) fwrite(tables[[n]], paste0(dir_res, n, ".csv"))

# capture.output keeps only the results (no R commands) in the text file
key_figures <- c("KEY FIGURES : CFPB complaints (checking/savings accounts + credit cards)",
                 paste("Period :", format(min(cfpb$`Date received`)), "->", format(end_date)), "",
                 unlist(lapply(names(tables), function(n)
                   c(paste("=====", n, "====="), capture.output(print(tables[[n]], nrows = 60)), ""))))
writeLines(key_figures, paste0(dir_res, "key_figures.txt"))

cat("\nDone :", length(tables), "tables in results/,",
    length(list.files(dir_charts, pattern = "png$")), "charts in charts/\n")
