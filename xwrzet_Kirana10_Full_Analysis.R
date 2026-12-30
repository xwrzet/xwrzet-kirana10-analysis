# =============================================================================
# KIRANA10 ANALYTICS CHALLENGE 2026 | ROUND 1
# Team: xwrzet | Team code: C313A8
# =============================================================================
# PURPOSE
# Reproduce the Part A answers, then calculate the supporting Part B evidence.
# The Power BI visuals were created separately from cleaned analysis outputs.
#
# HOW TO RUN
# 1. Put this script and all six original CSV files in the same project folder.
# 2. Set that folder as the R working directory (RStudio: Session > Set Working
#    Directory > To Source File Location), then run the complete script.
# 3. Install dependencies once: install.packages(c("tidyverse", "lubridate", "skimr"))
# 4. Inspect the printed answers and report tables. Clean CSV exports are saved
#    in a new output folder called powerbi_exports.
#
# OVERALL PSEUDOCODE
#   Import the six source tables; inspect structure, duplicates and missingness.
#   Remove exact duplicates and exclude QA accounts and test store S000.
#   Convert timestamps to IST and correct affected Pune amounts from paise.
#   Compute delivered-order contribution using the challenge cost model.
#   Calculate Part A questions A1 to A10 using their stated cohort definitions.
#   Reconcile November GMV; decompose the September-to-November margin change.
#   Examine the promotion, app conversion, refunds, deliveries and marketing.
#   Export cleaned tables and concise supporting tables for Power BI.
#
# IMPORTANT DEFINITIONS
# * An order is late when delivered_minutes > promised_minutes + 5.
# * Delivered-order figures use cleaned records. Time zones matter at month edges.
# * Refunds remain in rupees; only affected GMV, discount and delivery fees are
#   divided by 100. Association and accounting bridges do not establish causation.
# * A7's flagging threshold is a transparent investigation rule, not proof of fraud.
# =============================================================================

# 01 | LIBRARIES AND IMPORT ---------------------------------------------------
# Pseudocode: Load the required packages and read all six original CSVs.
# Why: A single, consistent import makes all later calculations reproducible.
library(tidyverse)
library(lubridate)
library(skimr)

# Import the six datasets
orders_raw <- read_csv("orders.csv", show_col_types = FALSE)
customers_raw <- read_csv("customers.csv", show_col_types = FALSE)
refunds_raw <- read_csv("refunds.csv", show_col_types = FALSE)
stores_raw <- read_csv("stores.csv", show_col_types = FALSE)
marketing_raw <- read_csv("marketing_spend.csv", show_col_types = FALSE)
sessions_raw <- read_csv("app_sessions_daily.csv", show_col_types = FALSE)

# 02 | DATA OVERVIEW AND QUALITY CHECKS ---------------------------------------
# Pseudocode: Profile each table, inspect duplicate order records and compare
# missing delivery details by order status. Inspect store-month GMV and daily
# Pune values to locate the change in monetary scale.
# Why: The overview identifies data-quality issues before calculating KPIs.
# The skim summaries provide data types, missingness and numeric distributions.

skim(orders_raw)
skim(customers_raw)
skim(refunds_raw)
skim(stores_raw)
skim(marketing_raw)
skim(sessions_raw)

# Number of exact duplicate rows
sum(duplicated(orders_raw))

# Number of repeated order IDs
sum(duplicated(orders_raw$order_id))

# Remove exact duplicates temporarily and check IDs again
orders_raw %>%
  distinct() %>%
  count(order_id) %>%
  filter(n > 1)

#Missing deliveries details
orders_raw %>%
  group_by(status) %>%
  summarise(
    orders = n(),
    missing_delivery_time = sum(is.na(delivered_minutes)),
    missing_rider = sum(is.na(rider_id)),
    .groups = "drop")

#Possible currency issue
orders_inspect <- orders_raw %>%
  distinct() %>%
  filter(
    !str_starts(customer_id, "QA"),
    store_id != "S000",
    status == "delivered"
  ) %>%
  mutate(
    order_ts_ist = with_tz(order_ts_utc, tzone = "Asia/Kolkata"),
    order_month = floor_date(order_ts_ist, unit = "month")
  )

#Median and average GMV for each store in each month
store_month_gmv <- orders_inspect %>%
  group_by(store_id, order_month) %>%
  summarise(
    orders = n(),
    median_gmv = median(gmv),
    mean_gmv = mean(gmv),
    .groups = "drop"
  )

store_month_gmv %>%
  arrange(desc(median_gmv)) %>%
  print(n = 30)

#Identify when the currency amount was changed
pune_daily_gmv <- orders_inspect %>%
  filter(store_id %in% c("P01", "P02", "P03")) %>%
  mutate(order_date_ist = as_date(order_ts_ist)) %>%
  group_by(store_id, order_date_ist) %>%
  summarise(
    orders = n(),
    median_gmv = median(gmv),
    min_gmv = min(gmv),
    max_gmv = max(gmv),
    .groups = "drop"
  )

pune_daily_gmv %>%
  filter(
    order_date_ist >= as.Date("2026-09-01"),
    order_date_ist <= as.Date("2026-09-30")
  ) %>%
  arrange(store_id, order_date_ist) %>%
  print(n = 100)

#Scale of discount and delivery fees
orders_inspect %>%
  filter(store_id %in% c("P01", "P02", "P03")) %>%
  mutate(order_date_ist = as_date(order_ts_ist)) %>%
  filter(
    order_date_ist >= as.Date("2026-09-01"),
    order_date_ist <= as.Date("2026-09-30")
  ) %>%
  group_by(store_id, order_date_ist) %>%
  summarise(
    median_gmv = median(gmv),
    max_discount = max(discount),
    max_delivery_fee = max(delivery_fee),
    .groups = "drop"
  ) %>%
  arrange(store_id, order_date_ist) %>%
  print(n = 100)

# 03 | CLEAN ORDERS AND NORMALISE THE CURRENCY --------------------------------
# Pseudocode: Remove exact duplicate order rows, exclude QA/test activity and
# keep delivered orders. For P01, P02 and P03 from 15 September, divide GMV,
# discount and delivery fees by 100 after conversion to IST.
# Why: Order metrics must use comparable records and monetary units.
# Note: orders_inspect above applies the first cleaning filters.

orders_clean <- orders_inspect %>%
  mutate(
    # Identify orders affected by the suspected unit change
    paise_order = store_id %in% c("P01", "P02", "P03") &
      as_date(order_ts_ist) >= as.Date("2026-09-15"),
    
    # Convert affected monetary fields to rupees
    gmv = if_else(paise_order, gmv / 100, gmv),
    discount = if_else(paise_order, discount / 100, discount),
    delivery_fee = if_else(
      paise_order,
      delivery_fee / 100,
      delivery_fee
    )
  )

#Check the values after correction
orders_clean %>%
  filter(store_id %in% c("P01", "P02", "P03")) %>%
  mutate(order_date_ist = as_date(order_ts_ist)) %>%
  filter(
    order_date_ist >= as.Date("2026-09-12"),
    order_date_ist <= as.Date("2026-09-18")
  ) %>%
  group_by(store_id, order_date_ist) %>%
  summarise(
    median_gmv = median(gmv),
    max_discount = max(discount),
    max_delivery_fee = max(delivery_fee),
    .groups = "drop"
  ) %>%
  arrange(store_id, order_date_ist) %>%
  print(n = 30)

#Number of records affected
orders_clean %>%
  count(paise_order)


# 04 | PART A: QUESTION A1 - REAL DELIVERED ORDERS ----------------------------
# Pseudocode: Filter clean delivered orders to 1 April through 30 November IST,
# then count the rows. Why: A1 asks for valid delivered orders, not raw rows.
a1 <- orders_clean %>%
  filter(
    as_date(order_ts_ist) >= as.Date("2026-04-01"),
    as_date(order_ts_ist) <= as.Date("2026-11-30")
  ) %>%
  summarise(clean_delivered_orders = n())

a1


# 05 | PART A: QUESTION A2 - OCTOBER NET REVENUE ------------------------------
# Pseudocode: Select October clean delivered orders; calculate GMV minus
# discount plus delivery fee for each order; sum and round to the nearest rupee.
# Why: The challenge defines net revenue before operating costs.

a2 <- orders_clean %>%
  filter(
    as_date(order_ts_ist) >= as.Date("2026-10-01"),
    as_date(order_ts_ist) < as.Date("2026-11-01")
  ) %>%
  mutate(
    net_revenue = gmv - discount + delivery_fee
  ) %>%
  summarise(
    number_of_orders = n(),
    total_gmv = sum(gmv),
    total_discount = sum(discount),
    total_delivery_fees = sum(delivery_fee),
    total_net_revenue = sum(net_revenue),
    answer_a2 = round(total_net_revenue)
  )

a2

# 06 | COST MODEL AND PART A QUESTION A3 - CONTRIBUTION PER ORDER -------------
# Pseudocode: Deduplicate and sum refunds by order, join them to clean orders,
# calculate each prescribed cost, then average margin for September and November.
# Why: Refunds must be counted once and costs applied consistently per order.

#Prepare the refunds amounts
refunds_by_order <- refunds_raw %>%
  distinct() %>%
  group_by(order_id) %>%
  summarise(
    total_refund = sum(amount_inr),
    .groups = "drop")

#Join refunds and calculate margin
orders_margin <- orders_clean %>%
  # Add each order's total refund
  left_join(refunds_by_order, by = "order_id") %>%
  
  mutate(
    # Orders with no matching refund have no refund cost
    total_refund = coalesce(total_refund, 0),
    
    net_revenue = gmv - discount + delivery_fee,
    cost_of_goods = 0.76 * gmv,
    rider_payout = 32 + 1.50 * delivered_minutes,
    packaging = 6,
    
    gateway_fee = if_else(
      payment_method %in% c("UPI", "card"),
      0.018 * net_revenue,
      0),
    
    contribution_margin = net_revenue -
      cost_of_goods -
      rider_payout -
      packaging -
      gateway_fee -
      total_refund)

a3 <- orders_margin %>%
  filter(
    (as_date(order_ts_ist) >= as.Date("2026-09-01") &
       as_date(order_ts_ist) < as.Date("2026-10-01")) |
      (as_date(order_ts_ist) >= as.Date("2026-11-01") &
         as_date(order_ts_ist) < as.Date("2026-12-01"))
  ) %>%
  mutate(
    order_month = floor_date(order_ts_ist, "month")
  ) %>%
  group_by(order_month) %>%
  summarise(
    number_of_orders = n(),
    average_cm = mean(contribution_margin),
    answer_a3 = round(average_cm, 2),
    .groups = "drop")

a3
a3 <- a3 %>% 
  mutate(answer_a3=sprintf("%.2f", answer_a3))
a3

# 07 | PART A QUESTION A4 - JULY COHORT REPEAT RATE ----------------------------
# Pseudocode: Identify the first and next delivered order per customer; restrict
# to qualifying sign-ups whose first delivered order occurred in July; count the
# cohort and the share with a second order within 720 hours.
# Why: The denominator includes cohort members who never placed a second order.

#Prepare customers sign-up time
customers_clean <- customers_raw %>%
  distinct() %>%
  filter(!str_starts(customer_id, "QA")) %>%
  mutate(
    signup_ts_ist = with_tz(signup_ts_utc, tzone = "Asia/Kolkata")
  )

#Sort customers' orders chronologically
first_two_orders <- orders_clean %>%
  arrange(customer_id, order_ts_ist, order_id) %>%
  group_by(customer_id) %>%
  mutate(order_number = row_number()) %>%
  filter(order_number <= 2) %>%
  ungroup()

first_orders <- first_two_orders %>%
  filter(order_number == 1) %>%
  select(customer_id, first_order_ts = order_ts_ist)

second_orders <- first_two_orders %>%
  filter(order_number == 2) %>%
  select(customer_id, second_order_ts = order_ts_ist)

#Join to the customer data and the July cohort
july_cohort <- customers_clean %>%
  inner_join(first_orders, by = "customer_id") %>%
  left_join(second_orders, by = "customer_id") %>%
  filter(
    as_date(signup_ts_ist) >= as.Date("2026-04-01"),
    as_date(first_order_ts) >= as.Date("2026-07-01"),
    as_date(first_order_ts) < as.Date("2026-08-01")
  ) %>%
  mutate(
    hours_to_second = as.numeric(
      difftime(second_order_ts, first_order_ts, units = "hours")
    ),
    repeat_within_30_days = !is.na(hours_to_second) &
      hours_to_second <= 720
  )

a4 <- july_cohort %>%
  summarise(
    cohort_size = n(),
    repeated_within_30_days = sum(repeat_within_30_days),
    repeat_rate_percent = 100 * mean(repeat_within_30_days),
    answer_a4_percent = round(repeat_rate_percent, 2)
  )

a4
a4 <- a4 %>% 
  mutate(answer_a4_percent=sprintf("%.2f", a4$answer_a4_percent))
a4

# 08 | PART A QUESTION A5 - LATE FIRST ORDER AND REPEAT ------------------------
# Pseudocode: Build the April-to-August first-order cohort; classify the first
# order using the five-minute grace period; compare repeat within 720 hours.
# Why: This measures association, not the causal effect of delivery delay.

first_orders_a5 <- first_two_orders %>%
  filter(order_number == 1) %>%
  select(
    customer_id,
    first_order_ts = order_ts_ist,
    promised_minutes,
    delivered_minutes
  )

#Create A5 cohort
a5_cohort <- customers_clean %>%
  inner_join(first_orders_a5, by = "customer_id") %>%
  left_join(second_orders, by = "customer_id") %>%
  filter(
    as_date(signup_ts_ist) >= as.Date("2026-04-01"),
    as_date(first_order_ts) >= as.Date("2026-04-01"),
    as_date(first_order_ts) < as.Date("2026-09-01")
  ) %>%
  mutate(
    first_order_status = if_else(
      delivered_minutes > promised_minutes + 5,
      "Late",
      "On time"
    ),
    hours_to_second = as.numeric(
      difftime(second_order_ts, first_order_ts, units = "hours")
    ),
    repeat_within_30_days = !is.na(hours_to_second) &
      hours_to_second <= 720
  )

#Calculate repeat rate separately for each group
a5 <- a5_cohort %>%
  group_by(first_order_status) %>%
  summarise(
    customers = n(),
    repeated_within_30_days = sum(repeat_within_30_days),
    repeat_rate_percent = 100 * mean(repeat_within_30_days),
    answer_a5_percent = round(repeat_rate_percent, 2),
    .groups = "drop"
  )

a5 <- a5 %>% 
  mutate(answer_a5_percent=sprintf("%.2f", a5$answer_a5_percent))
a5

# 09 | PART A QUESTION A6 - STORE DELIVERY PERFORMANCE -----------------------
# Pseudocode: Rank stores by November late share, then calculate the worst
# store's late share by Monday-starting week and find its first week above 25%.
# Why: The monthly ranking and onset date answer two different parts of A6.

#Compare stores in November
november_late_by_store <- orders_clean %>%
  filter(
    as_date(order_ts_ist) >= as.Date("2026-11-01"),
    as_date(order_ts_ist) < as.Date("2026-12-01")
  ) %>%
  mutate(
    late = delivered_minutes > promised_minutes + 5
  ) %>%
  group_by(store_id) %>%
  summarise(
    delivered_orders = n(),
    late_orders = sum(late),
    late_share_percent = 100 * mean(late),
    .groups = "drop"
  ) %>%
  arrange(desc(late_share_percent))

november_late_by_store

#Inspect all available weeks for B03
worst_store <- november_late_by_store %>%
  slice(1) %>%
  pull(store_id)

worst_store

worst_store_weekly <- orders_clean %>%
  filter(store_id == worst_store) %>%
  mutate(
    late = delivered_minutes > promised_minutes + 5,
    
    # Weeks start on Monday, as required by the brief
    week_start = floor_date(
      as_date(order_ts_ist),
      unit = "week",
      week_start = 1
    )
  ) %>%
  group_by(week_start) %>%
  summarise(
    delivered_orders = n(),
    late_orders = sum(late),
    late_share_percent = 100 * mean(late),
    .groups = "drop"
  ) %>%
  arrange(week_start)

worst_store_weekly %>%
  print(n = Inf)

#Identfy the first week with late share above 25%
a6 <- worst_store_weekly %>%
  filter(late_share_percent > 25) %>%
  slice(1) %>%
  mutate(store_id = worst_store) %>%
  select(
    store_id,
    week_start,
    delivered_orders,
    late_orders,
    late_share_percent
  )

a6

# 10 | PART A QUESTION A7 - REFUND INVESTIGATION -------------------------------
# Pseudocode: Rank riders by refunded-order count and rate, then flag customers
# with at least nine refunded orders involving the four identified riders.
# Join customer location and device; count accounts and total refunds to them.
# Why: Counts, rates and shared devices together identify the unusual network.
# The account threshold is an investigation rule; flags do not prove fraud.

#Compare refunds across riders
rider_refund_analysis <- orders_margin %>%
  group_by(rider_id) %>%
  summarise(
    delivered_orders = n(),
    refunded_orders = sum(total_refund > 0),
    refund_rate_percent = 100 * mean(total_refund > 0),
    total_refunded = sum(total_refund),
    refunded_customers = n_distinct(
      customer_id[total_refund > 0]
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(refunded_orders))

rider_refund_analysis %>%
  print(n = 20)

#Save the suspicious IDs
suspicious_riders <- c(
  "RD1598", "RD8567", "RD9255", "RD6214"
)

customer_refund_analysis <- orders_margin %>%
  mutate(
    refunded = total_refund > 0,
    suspicious_rider_refund = refunded &
      rider_id %in% suspicious_riders
  ) %>%
  group_by(customer_id) %>%
  summarise(
    delivered_orders = n(),
    total_refunded_orders = sum(refunded),
    suspicious_rider_refunds = sum(suspicious_rider_refund),
    total_refunded = sum(total_refund),
    .groups = "drop"
  )

customer_refund_analysis %>%
  arrange(desc(suspicious_rider_refunds)) %>%
  print(n = 20)

customer_refund_analysis %>%
  count(suspicious_rider_refunds) %>%
  arrange(suspicious_rider_refunds) %>%
  print(n = Inf)

suspected_group <- customer_refund_analysis %>%
  filter(suspicious_rider_refunds >= 9) %>%
  left_join(
    customers_clean %>%
      select(customer_id, city, device_id),
    by = "customer_id"
  )
suspected_group %>%
  summarise(
    customer_accounts = n(),
    unique_devices = n_distinct(device_id),
    total_refunded_to_accounts = sum(total_refunded),
    total_refunded_rounded = round(total_refunded_to_accounts)
  )
# Where are the accounts?
suspected_group %>%
  count(city, sort = TRUE)

# How many accounts share each device?
suspected_group %>%
  count(device_id, sort = TRUE)


# 11 | PART A QUESTION A8 - APP CONVERSION AND CITY MIX ------------------------
# Pseudocode: Sum sessions and orders by version for the overall rate. Then
# compare conversion within each city and weight the differences by v5 sessions.
# Why: The overall comparison can be distorted when versions have different
# city mixes; a within-city comparison still does not establish causation.

# Overall conversion by version
a8_overall <- sessions_raw %>%
  filter(
    date_ist >= as.Date("2026-09-01"),
    date_ist < as.Date("2026-12-01")
  ) %>%
  group_by(app_version) %>%
  summarise(
    total_sessions = sum(sessions),
    total_orders = sum(orders_placed),
    conversion_percent = 100 * total_orders / total_sessions,
    .groups = "drop"
  )

a8_overall

#Conversion within each city
city_version_conversion <- sessions_raw %>%
  filter(
    date_ist >= as.Date("2026-09-01"),
    date_ist < as.Date("2026-12-01")
  ) %>%
  group_by(city, app_version) %>%
  summarise(
    total_sessions = sum(sessions),
    total_orders = sum(orders_placed),
    conversion_percent = 100 * total_orders / total_sessions,
    .groups = "drop"
  )

city_version_conversion %>%
  arrange(city, app_version) %>%
  print(n = Inf)

#Compare versions within cities
city_comparison <- city_version_conversion %>%
  mutate(app_version = as.character(app_version)) %>%
  pivot_wider(
    id_cols = city,
    names_from = app_version,
    values_from = c(total_sessions, conversion_percent),
    names_glue = "{.value}_v{app_version}"
  ) %>%
  mutate(
    difference_pp = conversion_percent_v5 -
      conversion_percent_v4.9
  )

city_comparison %>%
  select(
    city,
    conversion_percent_v4.9,
    conversion_percent_v5,
    difference_pp,
    total_sessions_v5
  ) %>%
  print(n = Inf)
city_comparison %>%
  select(
    city,
    conversion_percent_v4.9,
    conversion_percent_v5,
    difference_pp,
    total_sessions_v5
  ) %>%
  print(n = Inf)
a8_weighted <- city_comparison %>%
  summarise(
    weighted_difference_pp = weighted.mean(
      difference_pp,
      w = total_sessions_v5
    )
  )

a8_weighted
a8_overall %>%
  mutate(conversion_display = sprintf("%.3f%%", conversion_percent))

a8_weighted %>%
  mutate(difference_display = sprintf("%.3f pp", weighted_difference_pp))

# 12 | PART A QUESTION A9 - FEST50 AND EXISTING CUSTOMERS ---------------------
# Pseudocode: Identify customers with a delivered order before 1 October;
# calculate their share of FEST50 orders and compare their average delivered-
# order GMV in August-September against October-November.
# Why: This separates existing-customer use from a claim of incremental demand.

#Identify existing customers

existing_customers <- orders_clean %>%
  filter(
    as_date(order_ts_ist) < as.Date("2026-10-01")
  ) %>%
  distinct(customer_id)

#Identify all orders under the discount
fest_orders <- orders_clean %>%
  filter(coupon_code == "FEST50") %>%
  mutate(
    existing_customer = customer_id %in%
      existing_customers$customer_id
  )

#Percentage of discount orders
a9_fest <- fest_orders %>%
  summarise(
    total_fest_orders = n(),
    fest_orders_existing = sum(existing_customer),
    existing_share_percent = 100 * mean(existing_customer)
  )

a9_fest

#Compare these customers average GMV
fest_existing_customers <- fest_orders %>%
  filter(existing_customer) %>%
  distinct(customer_id)
a9_gmv <- orders_clean %>%
  semi_join(fest_existing_customers, by = "customer_id") %>%
  mutate(
    order_date_ist = as_date(order_ts_ist),
    period = case_when(
      order_date_ist >= as.Date("2026-08-01") &
        order_date_ist < as.Date("2026-10-01") ~ "Aug–Sep",
      
      order_date_ist >= as.Date("2026-10-01") &
        order_date_ist < as.Date("2026-12-01") ~ "Oct–Nov",
      
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(period)) %>%
  group_by(period) %>%
  summarise(
    delivered_orders = n(),
    average_gmv = mean(gmv),
    .groups = "drop"
  )

a9_gmv
a9_fest %>%
  mutate(existing_share_display = sprintf("%.2f%%", existing_share_percent))

a9_gmv %>%
  mutate(average_gmv_display = sprintf("₹%.2f", average_gmv))

# 13 | PART A QUESTION A10 - OCTOBER CUSTOMER ACQUISITION COST ----------------
# Pseudocode: Sum October spend by channel; count qualifying October sign-ups
# by their acquisition channel; divide spend by sign-ups and rank paid channels.
# Why: Consistent periods and denominators make the CAC comparison meaningful.

#October spending by channel
october_spend <- marketing_raw %>%
  filter(
    date_ist >= as.Date("2026-10-01"),
    date_ist < as.Date("2026-11-01")
  ) %>%
  group_by(channel) %>%
  summarise(
    october_spend = sum(spend_inr),
    .groups = "drop"
  )

october_spend

#October sign-ups by acquisition channel
october_signups <- customers_clean %>%
  filter(
    as_date(signup_ts_ist) >= as.Date("2026-10-01"),
    as_date(signup_ts_ist) < as.Date("2026-11-01"),
    acquisition_channel %in% c(
      "google_ads", "meta_ads", "referral", "influencer"
    )
  ) %>%
  group_by(acquisition_channel) %>%
  summarise(
    october_signups = n(),
    .groups = "drop"
  )

october_signups

#Calculate CAC
a10 <- october_spend %>%
  left_join(
    october_signups,
    by = c("channel" = "acquisition_channel")
  ) %>%
  mutate(
    cac = october_spend / october_signups
  ) %>%
  arrange(cac)

a10
a10 %>%
  mutate(cac_display = sprintf("₹%.2f", cac))

# 14 | DISPLAY PART A ANSWERS -------------------------------------------------
# Pseudocode: Print each calculated object explicitly so the results are visible
# in both RStudio and a non-interactive Rscript run.
cat("\nA1: clean delivered orders\n"); print(a1)
cat("\nA2: October net revenue\n"); print(a2)
cat("\nA3: September and November contribution per order\n"); print(a3)
cat("\nA4: July cohort and repeat rate\n"); print(a4)
cat("\nA5: first-order timing and repeat rate\n"); print(a5)
cat("\nA6: worst store and first week above 25%\n"); print(a6)
cat("\nA7: suspected accounts, devices and refunds\n")
print(suspected_group %>% summarise(accounts = n(),
  devices = n_distinct(device_id), refunds = sum(total_refunded)))
cat("\nA8: overall conversion and weighted within-city difference\n")
print(a8_overall); print(a8_weighted)
cat("\nA9: FEST50 existing customers and basket values\n")
print(a9_fest); print(a9_gmv)
cat("\nA10: acquisition cost by channel\n"); print(a10)

# 15 | BOARD QUESTION 1 - MONTHLY GROWTH AND DASHBOARD RECONCILIATION ---------
# Pseudocode: Aggregate clean delivered orders and GMV by IST month. For the
# reconstructed November dashboard scope, correct monetary units first, then
# remove duplicates, test activity and non-delivered orders in that sequence.
# Why: Categories can overlap; sequential exclusions prevent double counting.
# The brief's dashboard amounts are rounded; the reconstruction is not an
# independently observed dashboard export.
monthly_clean <- orders_margin %>%
  mutate(month = as_date(floor_date(order_ts_ist, "month"))) %>%
  group_by(month) %>%
  summarise(delivered_orders = n(), clean_gmv = sum(gmv),
            average_cm = mean(contribution_margin), .groups = "drop")

nov_raw <- orders_raw %>%
  mutate(order_ts_ist = with_tz(order_ts_utc, "Asia/Kolkata"),
         paise_order = store_id %in% c("P01", "P02", "P03") &
           as_date(order_ts_ist) >= as.Date("2026-09-15"),
         gmv = if_else(paise_order, gmv / 100, gmv)) %>%
  filter(as_date(order_ts_ist) >= as.Date("2026-11-01"),
         as_date(order_ts_ist) < as.Date("2026-12-01"))
# Compare source columns only: calculated fields must not alter duplicate logic.
nov_dedup <- nov_raw %>% distinct()
nov_non_test <- nov_dedup %>%
  filter(!str_starts(customer_id, "QA"), store_id != "S000")
nov_delivered <- nov_non_test %>% filter(status == "delivered")
nov_gmv_reconciliation <- tibble(
  component = c("Reconstructed dashboard scope", "Less duplicates",
                "Less test activity", "Less non-delivered", "Clean delivered"),
  gmv_inr = c(sum(nov_raw$gmv),
              -(sum(nov_raw$gmv) - sum(nov_dedup$gmv)),
              -(sum(nov_dedup$gmv) - sum(nov_non_test$gmv)),
              -(sum(nov_non_test$gmv) - sum(nov_delivered$gmv)),
              sum(nov_delivered$gmv)))
print(monthly_clean); print(nov_gmv_reconciliation)

# 16 | BOARD QUESTION 2 - CONTRIBUTION MARGIN BRIDGE ---------------------------
# Pseudocode: Calculate each component as an average per delivered order for
# September and November. Subtract September from November for each component,
# splitting discount cost by FEST50 and splitting refunds by flagged account.
# Start at September CM and add the component changes to reach November CM.
# Why: Per-order differences isolate the accounting change from volume growth.
# Flagged-account refunds are an investigative proxy, not confirmed fraud.
flagged_ids <- suspected_group$customer_id
bridge_months <- orders_margin %>%
  filter(as_date(order_ts_ist) >= as.Date("2026-09-01"),
         as_date(order_ts_ist) < as.Date("2026-12-01")) %>%
  mutate(month = as_date(floor_date(order_ts_ist, "month"))) %>%
  filter(month %in% as.Date(c("2026-09-01", "2026-11-01"))) %>%
  group_by(month) %>%
  summarise(cm = mean(contribution_margin),
    fest_discount = -mean(if_else(coalesce(coupon_code, "") == "FEST50", discount, 0)),
    other_discount = -mean(if_else(coalesce(coupon_code, "") != "FEST50", discount, 0)),
    basket_after_goods = mean(gmv - cost_of_goods),
    flagged_refunds = -mean(if_else(customer_id %in% flagged_ids, total_refund, 0)),
    other_refunds = -mean(if_else(customer_id %in% flagged_ids, 0, total_refund)),
    rider_cost = -mean(rider_payout), gateway = -mean(gateway_fee),
    delivery_fees = mean(delivery_fee), .groups = "drop")
sep <- bridge_months %>% filter(month == as.Date("2026-09-01"))
nov <- bridge_months %>% filter(month == as.Date("2026-11-01"))
margin_bridge <- tibble(
  component = c("September CM", "FEST50 discounts", "Other discounts",
                "Basket after goods cost", "Flagged-account refunds", "Other refunds",
                "Rider payout", "Payment gateway", "Delivery fees", "November CM"),
  amount = c(sep$cm, nov$fest_discount - sep$fest_discount,
             nov$other_discount - sep$other_discount,
             nov$basket_after_goods - sep$basket_after_goods,
             nov$flagged_refunds - sep$flagged_refunds,
             nov$other_refunds - sep$other_refunds,
             nov$rider_cost - sep$rider_cost, nov$gateway - sep$gateway,
             nov$delivery_fees - sep$delivery_fees, nov$cm),
  step_order = seq_len(10))
stopifnot(isTRUE(all.equal(sum(margin_bridge$amount[1:9]),
                          margin_bridge$amount[10], tolerance = 1e-8)))
print(margin_bridge)

# 17 | BOARD VERDICTS - PROMOTION, APP, REFUNDS, DELIVERY AND MARKETING --------
# Pseudocode: Compare November FEST50 and other orders on volume, discounts and
# contribution. Retain the A8 city comparisons, rider analysis, flagged accounts,
# B03 weekly results and A10 CAC for the relevant report sections.
# Why: These tables connect each CEO verdict to the underlying measurements.
november_coupon_performance <- orders_margin %>%
  filter(as_date(order_ts_ist) >= as.Date("2026-11-01"),
         as_date(order_ts_ist) < as.Date("2026-12-01")) %>%
  mutate(coupon_group = case_when(coupon_code == "FEST50" ~ "FEST50",
                                  is.na(coupon_code) ~ "No coupon",
                                  TRUE ~ "Other coupon")) %>%
  group_by(coupon_group) %>%
  summarise(orders = n(), total_discount = sum(discount),
            average_cm = mean(contribution_margin),
            total_cm = sum(contribution_margin), .groups = "drop")
november_flagged_refunds <- orders_margin %>%
  filter(customer_id %in% flagged_ids,
         as_date(order_ts_ist) >= as.Date("2026-11-01"),
         as_date(order_ts_ist) < as.Date("2026-12-01")) %>%
  summarise(total_refunded = sum(total_refund),
            illustrative_20_percent = 0.20 * sum(total_refund))
# The 20% is an illustrative assumption, not an observed fraud rate or saving.
# Measure 30-day contribution per October sign-up, including customers without
# a delivered order. This window begins at sign-up, unlike A4/A5 repeat rates.
october_cohort_value <- customers_clean %>%
  filter(as_date(signup_ts_ist) >= as.Date("2026-10-01"),
         as_date(signup_ts_ist) < as.Date("2026-11-01"),
         acquisition_channel %in% c("google_ads", "meta_ads", "referral", "influencer")) %>%
  select(customer_id, signup_ts_ist, acquisition_channel) %>%
  left_join(orders_margin %>% select(customer_id, order_ts_ist, contribution_margin),
            by = "customer_id") %>%
  mutate(hours_after_signup = as.numeric(difftime(order_ts_ist, signup_ts_ist, units = "hours")),
         cm_in_30_days = if_else(!is.na(hours_after_signup) & hours_after_signup >= 0 &
                                   hours_after_signup <= 720, contribution_margin, 0)) %>%
  group_by(customer_id, acquisition_channel) %>%
  summarise(cm_first_30_days = sum(cm_in_30_days, na.rm = TRUE), .groups = "drop") %>%
  group_by(acquisition_channel) %>%
  summarise(signups = n(), average_30_day_cm_per_signup = mean(cm_first_30_days),
            .groups = "drop") %>%
  left_join(a10 %>% select(channel, cac), by = c("acquisition_channel" = "channel"))

# Illustrative scenarios, not forecasts; do not sum overlapping benefits.
fest_loss_scenario <- november_coupon_performance %>%
  filter(coupon_group == "FEST50") %>%
  summarise(observed_fest_cm = sum(total_cm),
            avoided_loss_if_all_disappear = -sum(total_cm))
influencer_spend_scenario <- a10 %>% filter(channel == "influencer") %>%
  summarise(october_spend = sum(october_spend),
            illustrative_half_spend = 0.5 * sum(october_spend))
print(october_cohort_value); print(fest_loss_scenario); print(influencer_spend_scenario)
print(november_coupon_performance); print(city_comparison)
print(rider_refund_analysis %>% slice_head(n = 10))
print(november_flagged_refunds); print(november_late_by_store)
print(worst_store_weekly); print(a10)

# 18 | EXPORT CLEAN DATA AND SUPPORTING TABLES FOR POWER BI --------------------
# Pseudocode: Create an output directory and write cleaned dimensions, the
# enriched delivered orders and report-level tables. Do not overwrite raw CSVs.
# Why: Power BI can import analysis-ready data without repeating the cleaning.
out_dir <- "powerbi_exports"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
write_csv(orders_margin, file.path(out_dir, "orders_clean.csv"))
write_csv(customers_clean, file.path(out_dir, "customers_clean.csv"))
write_csv(stores_raw %>% distinct() %>% filter(store_id != "S000"),
          file.path(out_dir, "stores_clean.csv"))
write_csv(sessions_raw, file.path(out_dir, "app_sessions_clean.csv"))
write_csv(monthly_clean, file.path(out_dir, "monthly_clean.csv"))
write_csv(nov_gmv_reconciliation, file.path(out_dir, "nov_gmv_reconciliation.csv"))
write_csv(margin_bridge, file.path(out_dir, "margin_bridge.csv"))
write_csv(november_coupon_performance, file.path(out_dir, "nov_coupon_performance.csv"))
write_csv(rider_refund_analysis, file.path(out_dir, "rider_refund_analysis.csv"))
write_csv(suspected_group, file.path(out_dir, "suspected_accounts.csv"))
write_csv(worst_store_weekly, file.path(out_dir, "worst_store_weekly.csv"))
write_csv(a10, file.path(out_dir, "october_channel_cac.csv"))
write_csv(october_cohort_value, file.path(out_dir, "october_channel_value.csv"))
cat("\nFinished. Clean data and supporting tables are in:", out_dir, "\n")
