# Hotel booking cancellations: what drives them, and what should the hotel change?
# Data: Antonio, de Almeida & Nunes (2019), "Hotel booking demand datasets",
#       via TidyTuesday (2020-02-11). ~119K bookings, two Portuguese hotels, 2015-2017.
# Run from this folder:  Rscript hotel_cancellations.R
# Needs: install.packages(c("tidyverse", "knitr"))

suppressPackageStartupMessages({ library(tidyverse); library(knitr) })
dir.create("data", showWarnings = FALSE); dir.create("figures", showWarnings = FALSE)

url  <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/master/data/2020/2020-02-11/hotels.csv"
path <- "data/hotels.csv"
if (!file.exists(path)) download.file(url, path, mode = "wb")
hotels <- read_csv(path, show_col_types = FALSE)

# ---- Clean ----------------------------------------------------------------
months <- month.name
hotels <- hotels |>
  filter(adr >= 0, adr < 1000) |>                          # drop refunds / data-entry outliers
  mutate(
    arrival_month = factor(arrival_date_month, levels = months),
    lead_band = cut(lead_time, c(-1, 7, 30, 90, 180, 365, Inf),
                    labels = c("0-7", "8-30", "31-90", "91-180", "181-365", "365+")),
    repeat_guest = if_else(is_repeated_guest == 1, "Repeat", "New"),
    prior_cancel = if_else(previous_cancellations > 0, "Has cancelled before", "No prior cancellations")
  )
# NOTE: reservation_status / reservation_status_date are excluded from modeling
# because they record the outcome itself (data leakage).

rate_by <- function(df, var) {
  df |> group_by({{ var }}) |>
    summarise(bookings = n(), cancel_rate = round(100 * mean(is_canceled), 1),
              avg_adr = round(mean(adr), 2), .groups = "drop")
}

overall   <- round(100 * mean(hotels$is_canceled), 1)
by_hotel  <- rate_by(hotels, hotel)
by_lead   <- rate_by(hotels, lead_band)
by_dep    <- rate_by(hotels, deposit_type)
by_seg    <- rate_by(hotels, market_segment) |> filter(bookings >= 100) |> arrange(desc(cancel_rate))
by_prior  <- rate_by(hotels, prior_cancel)
by_month  <- hotels |> group_by(hotel, arrival_month) |>
  summarise(cancel_rate = 100 * mean(is_canceled), avg_adr = mean(adr), .groups = "drop")

# ---- Charts ---------------------------------------------------------------
theme_set(theme_minimal(base_size = 12))
p1 <- ggplot(by_lead, aes(lead_band, cancel_rate)) +
  geom_col(fill = "#1f3a5f") + geom_text(aes(label = paste0(cancel_rate, "%")), vjust = -0.4) +
  labs(title = "Cancellation rate rises with booking lead time",
       x = "Days between booking and arrival", y = "Cancellation rate (%)")
ggsave("figures/cancel_by_lead_time.png", p1, width = 8, height = 4.5, dpi = 150)

p2 <- ggplot(by_seg, aes(reorder(market_segment, cancel_rate), cancel_rate)) +
  geom_col(fill = "#5b7fae") + coord_flip() +
  labs(title = "Cancellation rate by market segment", x = NULL, y = "Cancellation rate (%)")
ggsave("figures/cancel_by_segment.png", p2, width = 8, height = 4.5, dpi = 150)

p3 <- ggplot(by_month, aes(arrival_month, avg_adr, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point() +
  labs(title = "Average daily rate by arrival month", x = NULL, y = "Average daily rate (EUR)", colour = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("figures/adr_by_month.png", p3, width = 8, height = 4.5, dpi = 150)

# ---- Model: logistic regression on information known at booking time ------
set.seed(42)
model_df <- hotels |>
  transmute(is_canceled, lead_time, hotel, deposit_type, market_segment, customer_type,
            repeat_guest, previous_cancellations, booking_changes, total_of_special_requests,
            required_car_parking_spaces, adr, stays = stays_in_week_nights + stays_in_weekend_nights) |>
  mutate(across(where(is.character), ~ fct_lump_min(factor(.x), 50)))   # merge rare levels so the test set has no unseen ones
idx   <- sample(nrow(model_df), 0.7 * nrow(model_df))
train <- model_df[idx, ]; test <- model_df[-idx, ]
fit   <- glm(is_canceled ~ ., data = train, family = binomial)
test$p <- predict(fit, newdata = test, type = "response")

auc <- function(y, p) {                                   # Mann-Whitney AUC, no extra packages
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
model_auc <- round(auc(test$is_canceled, test$p), 3)
accuracy  <- round(100 * mean((test$p > 0.5) == test$is_canceled), 1)

odds <- tibble(term = names(coef(fit)), odds_ratio = round(exp(coef(fit)), 2)) |>
  filter(term != "(Intercept)") |> arrange(desc(odds_ratio))

# ---- Write results --------------------------------------------------------
lt  <- by_lead; first <- lt$cancel_rate[1]; last <- lt$cancel_rate[nrow(lt)]
nr  <- by_dep |> filter(deposit_type == "Non Refund")
nd  <- by_dep |> filter(deposit_type == "No Deposit")
lost_nights <- hotels |> filter(is_canceled == 1) |>
  summarise(n = sum(stays_in_week_nights + stays_in_weekend_nights), rev = sum(adr * (stays_in_week_nights + stays_in_weekend_nights)))

out <- c(
  "# Results (auto-generated by hotel_cancellations.R)", "",
  sprintf("- **%s** bookings analyzed; overall cancellation rate **%s%%**.", format(nrow(hotels), big.mark = ","), overall),
  sprintf("- Bookings made 0-7 days out cancel **%s%%** of the time vs. **%s%%** for 365+ days out.", first, last),
  sprintf("- Non-refundable deposits cancel at **%s%%** vs. **%s%%** with no deposit (a data-quality flag: see README).", nr$cancel_rate, nd$cancel_rate),
  sprintf("- Cancelled bookings represent ~**%s** room-nights and ~**EUR %sM** in booked revenue.",
          format(lost_nights$n, big.mark = ","), round(lost_nights$rev / 1e6, 1)),
  sprintf("- Logistic regression (booking-time info only): **AUC %s**, accuracy **%s%%** on a 30%% hold-out.", model_auc, accuracy),
  "", "## By hotel", kable(by_hotel), "", "## By lead time", kable(by_lead),
  "", "## By deposit type", kable(by_dep), "", "## By market segment", kable(by_seg),
  "", "## By cancellation history", kable(by_prior),
  "", "## Model odds ratios (top 10)", kable(head(odds, 10)))
writeLines(out, "results.md")
cat(out[1:8], sep = "\n")
