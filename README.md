# Hotel Booking Cancellations

**Question:** Which bookings are most likely to cancel, and what should a hotel change (deposits, overbooking, segment mix)?

**Tools:** R (tidyverse, ggplot2, logistic regression with `glm`)

## Data
[Hotel booking demand](https://github.com/rfordatascience/tidytuesday/tree/master/data/2020/2020-02-11) by Antonio, de Almeida & Nunes (2019), *Data in Brief*: about 119K bookings from a city hotel and a resort hotel in Portugal, 2015–2017. The script downloads it automatically.

## Method
1. Clean the data: drop negative and extreme daily rates, band the lead times, and flag repeat guests and prior cancellations.
2. Calculate cancellation rates by hotel, lead time, deposit type, market segment and cancellation history.
3. Fit a logistic regression using **only information known at booking time**. `reservation_status` is excluded because it records the outcome (leakage). Evaluate by AUC and accuracy on a 30% hold-out.

## Key findings
- **119,388** bookings had an overall cancellation rate of **37%**; the rate was **41.7%** at City Hotel and **27.8%** at Resort Hotel.
- Cancellation rates ranged from **9.6%** for bookings made 0-7 days ahead to **67.7%** for bookings made 365+ days ahead.
- Prior cancellers had a **91.6%** cancellation rate, compared with **33.9%** for guests with no prior cancellations.
- Cancelled bookings represented about **154,216** room-nights and **EUR 16.7M** in booked revenue; the model achieved **AUC 0.85** and **81.1%** accuracy.

Full tables: [`results.md`](results.md).

![Lead time](figures/cancel_by_lead_time.png)
![Segments](figures/cancel_by_segment.png)
![ADR by month](figures/adr_by_month.png)

## Recommendations
- Apply lead-time-based confirmation or cancellation terms: bookings made 365+ days ahead cancelled at **67.7%**, versus **9.6%** for bookings made 0-7 days ahead.
- Set inventory and overbooking buffers by market segment; **Groups** cancelled at **61.1%**, compared with **15.3%** for **Direct** bookings.
- Use prior cancellation history to prioritize reconfirmations, since prior cancellers had a **91.6%** cancellation rate versus **33.9%** for guests with no prior cancellations.

## Run it
```r
install.packages(c("tidyverse", "knitr"))
```
```bash
Rscript hotel_cancellations.R
```
