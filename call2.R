library(tidyverse)
library(lubridate)

secondcall <- read_csv("EMS-Incidents_2026-12-09_025535.csv")

secondcall <- secondcall |>
  mutate(dispatch_time = mdy_hms(
    `Incident Unit Notified By Dispatch Date Time (eTimes.03)`
    ),
    dispatch_done = mdy_hms(
      `Incident Unit Back In Service Date Time (eTimes.13)`
      )
    )

call_dur <- secondcall |>
  mutate(duration = as.numeric(
    dispatch_done - dispatch_time, units = "mins"
  ))

# negative durations?

call_dur |>
  filter(duration < 0) |>
  select(dispatch_time, dispatch_done, duration)


call_dur |>
  filter(duration < -1000000) |>
  select(dispatch_time, dispatch_done, duration)
# entered 2002 instead of 2022 

# fix 
call_dur <- call_dur |>
  mutate(
    dispatch_done = case_when(
      year(dispatch_done) %in% c(2001, 2002) ~
        dispatch_done %m+% years(20),
      TRUE ~ dispatch_done
    )
  )

# rerun
call_dur <- call_dur |>
  mutate(duration = as.numeric(
    dispatch_done - dispatch_time, units = "mins"
  ))

# other negatives
call_dur |>
  filter(duration < 0) |>
  select(dispatch_time, dispatch_done, duration) |>
  arrange(duration)

# one is just 00:00:00 idk
# two could be normal time instead of military (01:42 instead of 13:42?)
# other 2 idk i will just leave for now


# NAs
call_dur |>
  filter(is.na(duration)) |>
  summarise(
    missing_dispatch = sum(is.na(dispatch_time)),
    missing_done = sum(is.na(dispatch_done)),
    missing_both = sum(is.na(dispatch_time) & is.na(dispatch_done))
  )

# 6 missing dispatch, 151 missing done, 3 missing both

call_dur |>
  count(`Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)`,
        sort = TRUE)  


call_dur |>
  filter(
    !is.na(dispatch_time),
    is.na(dispatch_done)
  ) |>
  count(
    `Unit Disposition (3.4=itDisposition.099/3.5=eDisposition.27)`,
    sort = TRUE
  )

# most of the NAs occur when theres no patient contact involved?

call_dur |>
  filter(
    !is.na(dispatch_time),
    is.na(dispatch_done)
  ) |>
  summarise(
    missing_done = n(),
    has_home_time = sum(
      !is.na(`Incident Unit Back At Home Date Time (eTimes.15)`)
    )
  )

# NAs dont have home time either? Im just gonna work with other 6000

# move on
# mutual aid 148
call_dur |>
  count(`Capability of Unit (eResponse.07)`, sort = TRUE)

# arrange by date
calls_ordered <- call_dur |>
  filter(!is.na(dispatch_time)) |>
  arrange(dispatch_time)

calls_ordered <- calls_ordered |>
  mutate(
    previous_duration = lag(duration),
    previous_done = lag(dispatch_done),
    previous_dispatch = lag(dispatch_time)
  )

call_dur <- call_dur |>
  mutate(
    mutual_aid = grepl(
      "Call Turn Over / Mutual Aid",
      `Capability of Unit (eResponse.07)`,
      ignore.case = TRUE
    )
  )

calls_ordered <- call_dur |>
  filter(!is.na(dispatch_time)) |>
  arrange(dispatch_time) |>
  mutate(
    previous_duration = lag(duration),
    previous_dispatch = lag(dispatch_time),
    previous_done = lag(dispatch_done),
    previous_reason = lag(`Dispatch Reason (eDispatch.01)`),
  )

calls_ordered |>
  filter(mutual_aid == TRUE) |>
  select(
    dispatch_time,
    previous_dispatch,
    previous_duration,
    previous_done
  )

calls_ordered |>
  count(mutual_aid)
#durations of calls 1 before mutual aid
# now can find overlap, just spammed a bunch of stuff before bed




calls_before_mutual_aid <- calls_ordered |>
  filter(mutual_aid == TRUE) |>
  select(
    dispatch_time,
    previous_dispatch,
    previous_duration,
    previous_done,
    previous_reason
  )

calls_before_mutual_aid


# graph of durations of mutual aid calls

transfer <- calls_before_mutual_aid |>
  filter(previous_duration < 200) |>
ggplot(aes(x = previous_duration)) +
  geom_histogram(binwidth = 5, color = "white") +
  labs(title = "transfers included") +
  theme_minimal()


# graph comparing but only within 6 hours just to visualize a bit easier

calls_ordered |>
  filter(
    !is.na(previous_duration),
    previous_duration >= 0,
    previous_duration <= 1080,
    `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care"
  ) |>
ggplot(aes(x = mutual_aid, y = previous_duration, fill = mutual_aid)
) +
  geom_boxplot() +
  scale_x_discrete(labels = c("FALSE" = "No", "TRUE" = "Yes")) +
  theme_minimal()


# hist

calls_ordered |>
  filter(
    !is.na(previous_duration),
    previous_duration >= 0,
    previous_duration <= 240,
    `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care"
  ) |>
  ggplot(aes(x = previous_duration, fill = mutual_aid)
  ) +
  geom_histogram(alpha = 0.7) +
  theme_minimal()

# density
calls_ordered |>
  filter(
    !is.na(previous_duration),
    !is.na(mutual_aid),
    previous_duration >= 0,
    previous_duration <= 240,
    `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care"
  ) |>
  ggplot(aes(x = previous_duration, fill = mutual_aid)
  ) +
  geom_density(alpha = 0.7) +
  theme_minimal()

# count mean/avg

calls_ordered |>
  filter(
    !is.na(previous_duration),
    !is.na(mutual_aid),
    previous_duration >= 0,
    previous_duration <= 240,
    `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care"
  ) |>
  group_by(mutual_aid) |>
  summarise(
    count = n(),
    mean_dur = mean(previous_duration),
    med_dur = median(previous_duration)
  )

# filtering at 4 hours subjectively to not get crazy outliers

# test significance 
sig_test <- calls_ordered |>
  filter(
    !is.na(previous_duration),
    !is.na(mutual_aid),
    previous_duration >= 0,
    previous_duration <= 240,
  )

wilcox.test(
  previous_duration ~ mutual_aid,
  data = sig_test
)

# p-value = 7.845e-09 w/out filtering max duration
# p-value = 1.605e-05 w/ filtering max duration

# reasons before mutual aid
calls_before_mutual_aid |>
  group_by(previous_reason) |>
  summarise(
    n = n(),
    avg_duration = mean(previous_duration, na.rm = TRUE),
    median_duration = median(previous_duration, na.rm = TRUE)
  ) |>
  arrange(desc(avg_duration))


# im dumb... remove transfers and retry some stuff
call_dur_no_transfer <- call_dur |>
  filter(
    `Dispatch Reason (eDispatch.01)` !=
      "Transfer / Interfacility / Palliative Care"
  )



# fixed figure?

# graph of durations of mutual aid calls

transfer <- calls_ordered |>
  filter(previous_duration >= 0,
         previous_duration <= 240) |>
  ggplot(aes(x = previous_duration)) +
  geom_histogram(binwidth = 5, color = "white") +
  labs(title = "transfers included") +
  theme_minimal()


no_transfer <- calls_ordered |>
  filter(previous_duration >= 0,
         previous_duration <= 240,
         `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care") |>
  ggplot(aes(x = previous_duration)) +
  geom_histogram(binwidth = 5, color = "white") +
  labs(title = "no transfers") +
  theme_minimal()

library(patchwork)

no_transfer / transfer

# now look into which calls take the longest for 911 crew

calls_ordered |>
  filter(
    !is.na(previous_duration),
    !is.na(mutual_aid),
    duration >= 0,
    duration <= 240,
    `Dispatch Reason (eDispatch.01)` != "Transfer / Interfacility / Palliative Care"
  ) |>
  group_by(`Dispatch Reason (eDispatch.01)`) |>
  summarise(
    count = n(),
    avg_duration = mean(duration, na.rm = TRUE),
    median_duration = median(duration, na.rm = TRUE)
  ) |>
  arrange(desc(avg_duration))

# transfers are far and away the longest ones but we dont care about that bc
# it shouldnt be occupying 911 crew?

# standby, heart problems /aicd, chest pain (non-traumatic), stroke / cva,
# headache, weakness/lethargic


# previous reasons before mutual aid
calls_ordered |>
  filter(mutual_aid == TRUE) |>
  count(previous_reason, sort = TRUE)

# breathing problem, sick person, fall(s), 
# mvc / traffic / transportation incident, chest pain (non-traumatic)



# break up mutual aid by time
call_times <- call_dur |>
  filter(!is.na(dispatch_time)) |>
  mutate(
    year = year(dispatch_time),
    month = month(dispatch_time, label = TRUE, abbr = FALSE),
    hour = hour(dispatch_time),
    wday = wday(
      dispatch_time,
      label = TRUE,
      abbr = FALSE,
      week_start = 1
    ),
    season = case_when(
      month(dispatch_time) %in% c(12, 1, 2) ~ "Winter",
      month(dispatch_time) %in% c(3, 4, 5) ~ "Spring",
      month(dispatch_time) %in% c(6, 7, 8) ~ "Summer",
      month(dispatch_time) %in% c(9, 10, 11) ~ "Fall"
    )
  )

# summary season

call_times |>
  group_by(season) |>
  summarise(
    total_calls = n(),
    mutual_aid_calls = sum(mutual_aid, na.rm = TRUE),
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  )

# summer 3.29
# visualize

call_times |>
  group_by(season) |>
  summarise(
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  ) |>
  ggplot(aes
         (x = season, y = mutual_aid_rate)) +
  geom_col(fill = "mediumorchid3", color = "mistyrose4") +
  theme_minimal()


# summary month
call_times |>
  group_by(month) |>
  summarise(
    total_calls = n(),
    mutual_aid_calls = sum(mutual_aid, na.rm = TRUE),
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  )

# july and august 4% mutual aid, nothing else above 2.6
# visualize

call_times |>
  group_by(month) |>
  summarise(
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  ) |>
  ggplot(aes
         (x = month, y = mutual_aid_rate)) +
  geom_col(fill = "blanchedalmond", color = "cadetblue4") +
  theme_minimal()

# summary day of week
call_times |>
  group_by(wday) |>
  summarise(
    total_calls = n(),
    mutual_aid_calls = sum(mutual_aid, na.rm = TRUE),
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  )

# thursday/saturday
# visualize
call_times |>
  group_by(wday) |>
  summarise(
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  ) |>
  ggplot(aes
         (x = wday, y = mutual_aid_rate)) +
  geom_col(fill = "chartreuse4", color = "darkslategrey") +
  theme_minimal()

# summary hour
call_times |>
  group_by(hour) |>
  summarise(
    total_calls = n(),
    mutual_aid_calls = sum(mutual_aid, na.rm = TRUE),
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  )

# mutual aid dispatched at 4am-4:59am!?!
# visualize
call_times |>
  group_by(hour) |>
  summarise(
    mutual_aid_rate = 100 * mean(mutual_aid, na.rm = TRUE)
  ) |>
  ggplot(aes
         (x = hour, y = mutual_aid_rate)) +
  geom_col(fill = "coral2", color = "darkgoldenrod4") +
  theme_minimal()

# not really sure how to group these from here?
# dont want to lose information by grouping hours together or months together 
# or days of the week to then look at these in conjunction with dispatch reasons


# filter transfers
call_dur2 <- call_dur |>
  filter(
    !(`Type of Call (eResponse.05)` %in% c("Standby", "Medical Transport",
    "Interfacility Transport Hospital to Hospital", "Interfacility Transport (Routine)",
    "Interfacility Transport", "Hospital to Non-Hospital Facility Transfer"
    )))


call_dur3 <- call_dur |>
  filter(
    (`Type of Call (eResponse.05)` %in% c("Medical Transport",
    "Interfacility Transport Hospital to Hospital", "Interfacility Transport (Routine)",
    "Interfacility Transport", "Hospital to Non-Hospital Facility Transfer"
    )))




# acf plot of calls on a day 
library(tsibble)

daily_calls <- call_dur |>
  filter(!is.na(dispatch_time)) |>
  mutate(date = as.Date(dispatch_time)) |>
  group_by(date) |>
  summarise(num_calls = n()) |>
  arrange(date)


daily_calls |>
  ggplot(aes(x = date, y = num_calls)) +
  geom_line() +
  theme_bw()

# complete will count the days with 0 calls
daily_calls <- daily_calls |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)



# create tibble
tbl <- daily_calls |>
  as_tsibble(index = date)

tbl |>
  autoplot() +
  theme_bw()

# create acf
tbl |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )

tbl |>
  ggtime::gg_tsdisplay(
    difference(num_calls),
    plot_type = "partial"
  )

# MA(1)?
# ARIMA(0,1,1)?
library(fable)
library(feasts)
library(ggtime)
library(lubridate)

tbl_fits <- tbl |>
  model(
    arima011 = ARIMA(num_calls ~ pdq(0, 1, 1)),
    hk = ARIMA(num_calls),
    search = ARIMA(num_calls, stepwise = FALSE)
  )

tbl_fits |>
  glance() |>
  arrange(AICc) |>
  dplyr::select(.model:BIC)

tbl_fits |>
  dplyr::select(search) |>
  gg_tsresiduals(plot_type = "partial")

# ARIMA(1,1,1)(1,0,1)[7]

tbl_fits |>
  select(search) |>
  report()

tbl_fits |>
  dplyr::select(arima011) |>
  gg_tsresiduals()

# plot
tbl_fits |>
  augment() |>
  ggplot() +
  geom_line(
    data = tbl,
    aes(x = date, y = num_calls)
  ) +
  geom_line(aes(x = date, y = .fitted, col = .model)) +
  theme_bw()

# is ARIMA(1,1,1)(1,0,1)[7] best or consequence of pqPQ?
# look at residuals of this fit - looks good

# drift - day before and same day of last week matter

# regression - fit ts models that accounts for day of week
# day of week and month indicators and their interaction - 
# impact of day of week depends on time of year
# y ~ t + dow^7 * month


# regression time
reg <- daily_calls |>
  mutate(
    t = as.numeric(date - min(date)),
    dow = factor(lubridate::wday(date, label = TRUE),
                 ordered = FALSE),
    month = factor(lubridate::month(date, label = TRUE),
                   ordered = FALSE)
  )

# fit models

int <- lm(num_calls ~ t + dow * month, reg)
add <- lm(num_calls ~ t + dow + month, reg)

# assumptions
par(mfrow = c(2,2))
plot(int)

# independence probably violated, 
# Q-Q maybe not great
# idk wtf is happening in my scale location

# residuals
par(mfrow = c(2, 2))
acf(resid(int))
pacf(resid(int))
acf(resid(add))
pacf(resid(add))

# idk
anova(add, int)
# seems unnecessary
summary(add)
summary(int)


# daily lag
daily_lag |>
  ggplot() +
  geom_jitter(aes(x = num_calls, y = yesterday_calls))



# just 2025 on

# complete will count the days with 0 calls
daily_calls25 <- daily_calls |>
  filter(date > as_date("2025-01-01")) |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)



# create tibble
tbl25 <- daily_calls25 |>
  as_tsibble(index = date)

tbl25 |>
  autoplot() +
  theme_bw()

# create acf
tbl25 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )

# 2024 on

# complete will count the days with 0 calls
daily_calls24 <- daily_calls |>
  filter(date > as_date("2024-01-01")) |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)



# create tibble
tbl24 <- daily_calls24 |>
  as_tsibble(index = date)

tbl24 |>
  autoplot() +
  theme_bw()

# create acf
tbl24 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )

# maybe most important plot i have?

# bro what the fuck

# maybe weekly?
weekly_calls25 <- daily_calls |>
  filter(date >= as.Date("2025-01-01")) |>
  mutate(week = floor_date(date, unit = "week", week_start = 1)) |>
  group_by(week) |>
  summarise(num_calls = sum(num_calls), .groups = "drop") |>
  complete(
    week = seq(min(week), max(week), by = "week"),
    fill = list(num_calls = 0)
  ) |>
  arrange(week)


# tsibble
tbl_w25 <- weekly_calls25 |>
  as_tsibble(index = week)

tbl_w25 |>
  autoplot(num_calls) +
  theme_bw()

# acf
tbl_w25 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )


# start 2024
weekly_calls24 <- daily_calls |>
  filter(date >= as.Date("2024-01-01")) |>
  mutate(week = floor_date(date, unit = "week", week_start = 1)) |>
  group_by(week) |>
  summarise(num_calls = sum(num_calls), .groups = "drop") |>
  complete(
    week = seq(min(week), max(week), by = "week"),
    fill = list(num_calls = 0)
  ) |>
  arrange(week)


# tsibble
tbl_w24 <- weekly_calls24 |>
  as_tsibble(index = week)

tbl_w24 |>
  autoplot(num_calls) +
  theme_bw()


tbl_w24 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )


# test model now?
# split 20/80?
train <- tbl24 |>
  filter(date <= max(tbl24$date) - 200)

test <- tbl24 |>
  filter(date > max(tbl24$date) - 200)

# look at training plots
train |>
  gg_tsdisplay(num_calls, plot_type = "partial", lag_max = 35)

# try some models

fits <- train |>
  model(
    arima100 = ARIMA(num_calls ~ pdq(1, 0, 0)),
    sarima000100 = ARIMA(num_calls ~ pdq(0, 0, 0) + PDQ(1, 0, 0)),
    sarima100100 = ARIMA(num_calls ~ pdq(1, 0, 0) + PDQ(1, 0, 0)),
# hk alg
    hk = ARIMA(num_calls),
# deeper search 
    search = ARIMA(num_calls, stepwise = FALSE,
                   approximation = FALSE),
    mean = MEAN(num_calls)
  )

# check AICc
fits |>
  glance() |>
  arrange(AICc)

fits$hk
fits$search
# 000101[7]

fcs <- fits |>
  forecast(h = nrow(test))

fcs |>
  accuracy(bind_rows(train, test)) |>
  arrange(RMSE)

# check residuals
fits |>
  dplyr::select(search) |>
  gg_tsresiduals(plot_type = "partial", lag_max = 35)




# redo
# no transfers
daily_calls2 <- call_dur2 |>
  filter(!is.na(dispatch_time)) |>
  mutate(date = as.Date(dispatch_time)) |>
  group_by(date) |>
  summarise(num_calls = n()) |>
  arrange(date)

# complete will count the days with 0 calls
daily_calls24 <- daily_calls2 |>
  filter(date >= as_date("2024-01-01")) |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)


# create tibble
tbl24 <- daily_calls24 |>
  as_tsibble(index = date)

tbl24 |>
  autoplot() +
  theme_bw()

# create acf
tbl24 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )


# redo
# only transfers
daily_calls3 <- call_dur3 |>
  filter(!is.na(dispatch_time)) |>
  mutate(date = as.Date(dispatch_time)) |>
  group_by(date) |>
  summarise(num_calls = n()) |>
  arrange(date)

# complete will count the days with 0 calls
daily_calls24 <- daily_calls3 |>
  filter(date >= as_date("2024-01-01")) |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)


# create tibble
tbl24 <- daily_calls24 |>
  as_tsibble(index = date)

tbl24 |>
  autoplot() +
  theme_bw()

# create acf
tbl24 |>
  ggtime::gg_tsdisplay(
    num_calls,
    plot_type = "partial"
  )


# be able to explain the transfer shift time series very well !!


# time series with day/night shifts from sebby code - see if i can have them on
# same acf and pacf plots bc they should be independent. !!

# look at the day shift where most calls are exclude
# the pickup stuff from community of transfer van 

# what time of day transfers come in - hourly time series? in relation to
# 911 calls as well so transfer crews can pick up (is this useful?)
# when are most of calls - should we not schedule transfers then

# how many calls are ending after 6pm for transfers and by how much?

# filter by day and proportion of calls 
# x time of day, group by day, plot where clear time for last call is (etimes13)

# transfer crew has taken the call (no shift second call - ems shift itresponse.005)



# selecting for all transfer calls (dur3) after 1/1/2024 and taking only the last
# cleared call

call_dur3 <- call_dur |>
  filter(
    (`Type of Call (eResponse.05)` %in% 
       c("Medical Transport",
        "Interfacility Transport Hospital to Hospital", "Interfacility Transport (Routine)",
        "Interfacility Transport", "Hospital to Non-Hospital Facility Transfer"
    )))



last_call <- call_dur3 |>
  filter(!is.na(dispatch_time), !is.na(dispatch_done)) |>
  mutate(date = as.Date(dispatch_time)) |>
  filter(date >= as_date("2024-01-01")) |>
  group_by(date) |>
  slice_max(dispatch_done, n = 1, with_ties = FALSE) |>
  ungroup()

# convert dates to # so easier to graph
last_call <- last_call |>
  mutate(
    clear_time = hour(dispatch_done) +
      minute(dispatch_done) / 60 +
      24 * as.numeric(as.Date(dispatch_done) - date)
  )

# visualize
last_call |>
  ggplot(aes(x = date, y = clear_time)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 18,
             color = "red",
             linetype = "dashed") +
  theme_bw()

# look at only calls after 6
last_call6 <- last_call |>
  mutate(after_6 = clear_time > 18)

# proportion of last calls after 6
last_call_prop6 <- last_call6 |>
  group_by(after_6) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop6 |>
  ggplot(aes(x = after_6, y = proportion, fill = after_6)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")

# look at after 8 because ending after 6 isnt that crazy

# look at only calls after 8
last_call8 <- last_call |>
  mutate(after_8 = clear_time > 20)

# proportion of last calls after 8
last_call_prop8 <- last_call8 |>
  group_by(after_8) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop8 |>
  ggplot(aes(x = after_8, y = proportion, fill = after_8)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")

# repeat
# look at only calls after 10
last_call10 <- last_call |>
  mutate(after_10 = clear_time > 22)

# proportion of last calls after 10
last_call_prop10 <- last_call10 |>
  group_by(after_10) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop10 |>
  ggplot(aes(x = after_10, y = proportion, fill = after_10)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")


# time series?
daily_clear <- last_call |>
  select(date, clear_time) |>
  arrange(date)


daily_clear |>
  ggplot(aes(x = date, y = clear_time)) +
  geom_line() +
  geom_hline(yintercept = 18,
             color = "red",
             linetype = "dashed") +
  theme_bw()


daily_clear <- daily_clear |>
  tidyr::complete(
    date = seq(min(date), max(date), by = "day")
  ) |>
  arrange(date)


tbl_clear <- daily_clear |>
  as_tsibble(index = date)

tbl_clear |>
  autoplot(clear_time) +
  theme_bw()

tbl_clear |>
  ggtime::gg_tsdisplay(
    clear_time,
    plot_type = "partial",
    lag_max = 35
  )

#i dont think this is super helpful

# i should also look at when calls are coming in
# create new variable for duration and start time of last call
last_call <- last_call |>
  mutate(
    start_time = hour(dispatch_time) +
      minute(dispatch_time) / 60,
    duration_hours = as.numeric(
      difftime(dispatch_done, dispatch_time, units = "hours")
    )
  )

# visualize dispatch vs clear
last_call |>
  ggplot(aes(x = start_time, y = clear_time)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 18,
             color = "red",
             linetype = "dashed") +
  geom_vline(xintercept = 18,
             color = "red",
             linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_bw()

# why are calls starting after 6 thats probably messing it uP?
# most of these are occuring in 2024

# look at it all again for 2025
last_call25 <- call_dur3 |>
  filter(!is.na(dispatch_time), !is.na(dispatch_done)) |>
  mutate(date = as.Date(dispatch_time)) |>
  filter(date >= as_date("2025-01-01")) |>
  group_by(date) |>
  slice_max(dispatch_done, n = 1, with_ties = FALSE) |>
  ungroup()

# convert dates to # so easier to graph
last_call25 <- last_call25 |>
  mutate(
    clear_time = hour(dispatch_done) +
      minute(dispatch_done) / 60 +
      24 * as.numeric(as.Date(dispatch_done) - date)
  )

# visualize
last_call25 |>
  ggplot(aes(x = date, y = clear_time)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 18,
             color = "red",
             linetype = "dashed") +
  theme_bw()

# look at only calls after 6
last_call6_25 <- last_call25 |>
  mutate(after_6 = clear_time > 18)

# proportion of last calls after 6
last_call_prop6_25 <- last_call6_25 |>
  group_by(after_6) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop6_25 |>
  ggplot(aes(x = after_6, y = proportion, fill = after_6)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")

# look at after 8 because ending after 6 isnt that crazy

# look at only calls after 8
last_call8_25 <- last_call25 |>
  mutate(after_8 = clear_time > 20)

# proportion of last calls after 8
last_call_prop8_25 <- last_call8_25 |>
  group_by(after_8) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop8_25 |>
  ggplot(aes(x = after_8, y = proportion, fill = after_8)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")

# repeat
# look at only calls after 10
last_call10_25 <- last_call25 |>
  mutate(after_10 = clear_time > 22)

# proportion of last calls after 10
last_call_prop10_25 <- last_call10_25 |>
  group_by(after_10) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(proportion = n / sum(n))

# graph
last_call_prop10_25 |>
  ggplot(aes(x = after_10, y = proportion, fill = after_10)) +
  geom_col() +
  geom_text(aes(label = scales::percent(proportion)),
            vjust = -0.5) +
  scale_y_continuous(labels = scales::percent,
                     limits = c(0, 1.1)) +
  theme_bw() +
  theme(legend.position = "none")


# i should also look at when calls are coming in
# create new variable for duration and start time of last call
last_call25 <- last_call25 |>
  mutate(
    start_time = hour(dispatch_time) +
      minute(dispatch_time) / 60,
    duration_hours = as.numeric(
      difftime(dispatch_done, dispatch_time, units = "hours")
    )
  )

# visualize dispatch vs clear
last_call25 |>
  ggplot(aes(x = start_time, y = clear_time)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 18,
             color = "red",
             linetype = "dashed") +
  geom_vline(xintercept = 18,
             color = "red",
             linetype = "dashed") +
  geom_smooth(method = "lm", se = FALSE) +
  theme_bw()



# compare durations of calls that clear before vs after 6pm
last_call6 <- last_call6 |>
  mutate(
    start_time = hour(dispatch_time) +
      minute(dispatch_time) / 60,
    duration_hours = as.numeric(
      difftime(dispatch_done, dispatch_time, units = "hours")
    )
  )


last_call6 |>
  group_by(after_6) |>
  summarise(
    n = n(),
    mean_start = mean(start_time, na.rm = TRUE),
    median_start = median(start_time, na.rm = TRUE),
    mean_duration = mean(duration_hours, na.rm = TRUE),
    median_duration = median(duration_hours, na.rm = TRUE)
  )

# calls starting average of 3:45 are taking over 5 hours on average?

last_call8 <- last_call8 |>
  mutate(
    start_time = hour(dispatch_time) +
      minute(dispatch_time) / 60,
    duration_hours = as.numeric(
      difftime(dispatch_done, dispatch_time, units = "hours")
    )
  )

last_call8 |>
  group_by(after_8) |>
  summarise(
    n = n(),
    mean_start = mean(start_time, na.rm = TRUE),
    median_start = median(start_time, na.rm = TRUE),
    mean_duration = mean(duration_hours, na.rm = TRUE),
    median_duration = median(duration_hours, na.rm = TRUE)
  )

# same trend 5.5 hours vs 4 hours but its starting at 5pm??


last_call6 |>
  ggplot(aes(x = factor(after_6), y = start_time)) +
  geom_boxplot() +
  theme_bw()

# test significant start times way later
t.test(start_time ~ after_6, data = last_call6)

last_call6 |>
  ggplot(aes(x = factor(after_6), y = duration_hours)) +
  geom_boxplot() +
  theme_bw()

# test significant duration longer
t.test(duration_hours ~ after_6, data = last_call6)

# and for after 8pm
last_call8 |>
  ggplot(aes(x = factor(after_8), y = start_time)) +
  geom_boxplot() +
  theme_bw()

# test significant start times way later
t.test(start_time ~ after_8, data = last_call8)

last_call8 |>
  ggplot(aes(x = factor(after_8), y = duration_hours)) +
  geom_boxplot() +
  theme_bw()

# test significant duration longer
t.test(duration_hours ~ after_8, data = last_call8)



# what time of day transfers come in - hourly time series? in relation to
# 911 calls as well so transfer crews can pick up (is this useful?)

# transfer variables
call_dur4 <- call_dur |>
  mutate(
    transfer = `Type of Call (eResponse.05)` %in% c(
      "Standby", "Medical Transport", "Interfacility Transport Hospital to Hospital",
      "Interfacility Transport (Routine)", "Interfacility Transport",
      "Hospital to Non-Hospital Facility Transfer"
    ),
    dispatch_hour = hour(dispatch_time)
  )

# calls by hour
hourly_calls <- call_dur4 |>
  filter(!is.na(dispatch_hour)) |>
  group_by(dispatch_hour, transfer) |>
  summarise(num_calls = n(), .groups = "drop") |>
  tidyr::complete(
    dispatch_hour = 0:23,
    transfer,
    fill = list(num_calls = 0)
  )

# visualize
hourly_calls |>
  ggplot(aes(x = dispatch_hour,
             y = num_calls,
             color = factor(transfer))) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 0:23) +
  theme_bw()

# idk how useful this is
# peaks of transfer calls vs non transfers - dont think it shows that much




# I should look at where these longer calls are going
# for example, are they scheduling Burlington transfers for 3pm? 
  

# if i want to look at time series of the altered day/night shifts

# change the incident six hour range of day 24 to incideint date time and do
# greater than less thans for that (might need to split for only time).h


all_911_shifts <- secondcall |>
  mutate(
    incident_datetime = mdy_hms(`Incident Date Time`),
    incident_hour = hour(incident_datetime),
    incident_date = as_date(incident_datetime),
    shift = case_when(
      incident_hour < 6 ~ paste(incident_date - 1, "night"),
      incident_hour >= 18 ~ paste(incident_date, "night"),
      incident_hour >= 6 & incident_hour < 18 ~ paste(incident_date, "day")
    )
  )


# calls per shift
shift_calls <- all_911_shifts |>
  filter(!is.na(shift)) |>
  group_by(shift) |>
  summarise(num_calls = n(), .groups = "drop") |>
  separate(shift, into = c("date", "shift_type"), sep = " ") |>
  mutate(date = as_date(date)) |>
  arrange(date)

# shifts with no calls complete
shift_calls <- shift_calls |>
  complete(
    date = seq(min(date), max(date), by = "day"),
    shift_type = c("day", "night"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)

# day and night tsibble

tbl_day <- shift_calls |>
  filter(shift_type == "day",
         date >= as_date("2024-01-01")) |>
  as_tsibble(index = date)

tbl_night <- shift_calls |>
  filter(shift_type == "night",
         date >= as_date("2024-01-01")) |>
  as_tsibble(index = date)

# acf pacf
tbl_day |>
  gg_tsdisplay(num_calls, plot_type = "partial")

tbl_night |>
  gg_tsdisplay(num_calls, plot_type = "partial")


# repeat now for peak hours 9-9 


peak_911_shifts <- secondcall |>
  mutate(
    incident_datetime = mdy_hms(`Incident Date Time`),
    incident_hour = hour(incident_datetime),
    incident_date = as_date(incident_datetime),
    shift = case_when(
      incident_hour < 9 ~ paste(incident_date - 1, "night"),
      incident_hour >= 21 ~ paste(incident_date, "night"),
      incident_hour >= 9 & incident_hour < 21 ~ paste(incident_date, "day")
    )
  )


# calls per shift
peak_shift_calls <- peak_911_shifts |>
  filter(!is.na(shift)) |>
  group_by(shift) |>
  summarise(num_calls = n(), .groups = "drop") |>
  separate(shift, into = c("date", "shift_type"), sep = " ") |>
  mutate(date = as_date(date)) |>
  arrange(date)

# shifts with no calls complete
peak_shift_calls <- peak_shift_calls |>
  complete(
    date = seq(min(date), max(date), by = "day"),
    shift_type = c("day", "night"),
    fill = list(num_calls = 0)
  ) |>
  arrange(date)

# day and night tsibble

peak_tbl_day <- peak_shift_calls |>
  filter(shift_type == "day",
         date >= as_date("2024-01-01")) |>
  as_tsibble(index = date)

peak_tbl_night <- peak_shift_calls |>
  filter(shift_type == "night",
         date >= as_date("2024-01-01")) |>
  as_tsibble(index = date)

# acf pacf
peak_tbl_day |>
  gg_tsdisplay(num_calls, plot_type = "partial")

peak_tbl_night |>
  gg_tsdisplay(num_calls, plot_type = "partial")



# go back to my after 6pm code and split it up into scheduled transfers 
# (to see if her anecdotal stuff is true) and all unschedule transfers
# (to see if they should considering changing their primary transfer shift time)

# ok no easy way to split into scheduled and unscheduled but most are probably
# unscheduled so primary focus should be on the shift time (12-8 vs 10-6)


# proportion of calls between 10 and 12
# if a call is initiated before 10am on week day it is almost always scheduled
# most are unscheduled
# mileage of calls (do transfer calls take longer or are they going further)
# use eResponse.22 - eResponse.19 for incident mileage


# create start and clear time categories
last_call_prop <- last_call |>
  mutate(clear_time_cat = case_when(
    clear_time < 10 ~ "Before 10am",
    clear_time >= 10 & clear_time <= 12 ~ "Between 10am and 12pm",
    clear_time >= 12 & clear_time < 18 ~ "Between 12pm and 6pm",
    clear_time >= 18 & clear_time < 20 ~ "Between 6pm and 8pm",
    clear_time >= 20 ~ "After 8pm"
    ),
    start_time_cat = case_when(
      start_time < 10 ~ "Before 10am",
      start_time >= 10 & start_time <= 12 ~ "Between 10am and 12pm",
      start_time >= 12 & start_time < 18 ~ "Between 12pm and 6pm",
      start_time >= 18 & start_time < 20 ~ "Between 6pm and 8pm",
      start_time >= 20 ~ "After 8pm"  
    ))
    
    
    
# graph start times
last_call_prop |>
  group_by(start_time_cat) |>
  summarise(n = n()) |>
  mutate(proportion = n / sum(n)) |>
  ggplot() +
  geom_col(aes(x = start_time_cat, y = proportion)) +
  scale_x_discrete(limits = c(
    "Before 10am",
    "Between 10am and 12pm",
    "Between 12pm and 6pm",
    "Between 6pm and 8pm",
    "After 8pm"
  )) +
  theme_bw()


# graph clear times
last_call_prop |>
  group_by(clear_time_cat) |>
  summarise(n = n()) |>
  mutate(proportion = n / sum(n)) |>
  ggplot() +
  geom_col(aes(x = clear_time_cat, y = proportion)) +
  scale_x_discrete(limits = c(
    "Before 10am",
    "Between 10am and 12pm",
    "Between 12pm and 6pm",
    "Between 6pm and 8pm",
    "After 8pm"
  )) +
  theme_bw()
         

# next step: am i getting more calls that start btwn 10 and 12 or am i getting
# more calls that clear after 8 but start before 6


# visualized: distribution of call end times just after 6 (6:30, 7, 7:30...)
# color by something to explain those late calls - destination


# start times of calls clearing after 6pm
last_call_prop |>
  filter(clear_time > 18) |>
  group_by(start_time_cat) |>
  summarise(n = n()) |>
  mutate(proportion = n / sum(n)) |>
  ggplot() +
  geom_col(aes(x = start_time_cat, y = proportion)) +
  scale_x_discrete(limits = c(
    "Before 10am",
    "Between 10am and 12pm",
    "Between 12pm and 6pm",
    "Between 6pm and 8pm",
    "After 8pm"
  )) +
  theme_bw()

# start times of calls clearing after 8pm
last_call_prop |>
  filter(clear_time > 20) |>
  group_by(start_time_cat) |>
  summarise(n = n()) |>
  mutate(proportion = n / sum(n)) |>
  ggplot() +
  geom_col(aes(x = start_time_cat, y = proportion)) +
  scale_x_discrete(limits = c(
    "Before 10am",
    "Between 10am and 12pm",
    "Between 12pm and 6pm",
    "Between 6pm and 8pm",
    "After 8pm"
  )) +
  theme_bw()


# distribution of clear times after 6pm that start during 10-6 shift
last_call |>
  filter(clear_time > 18,
         clear_time < 30,
         start_time >= 10,
         start_time < 18) |>
  ggplot(aes(x = clear_time)) +
  geom_histogram(binwidth = 0.5, boundary = 18, color = "white") +
  scale_x_continuous(breaks = seq(18, 30, 0.5)) +
  theme_bw() 

# proportion of calls clearing after 6 every 30 min
last_call |>
  filter(clear_time > 18,
         clear_time < 30,
         start_time >= 10,
         start_time < 18) |>
  ggplot(aes(x = clear_time)) +
  geom_histogram(
    aes(y = after_stat(count / nrow(last_call))),
    color = "blanchedalmond",
    binwidth = 0.5,
    boundary = 18
  ) +
  geom_vline(xintercept = 20, color = "red", linewidth = 2) +
  scale_x_continuous(breaks = seq(18, 30, 0.5)) +
  theme_bw()


# proportion of calls starting between 10-12
last_call |>
  filter(clear_time > 10,
         clear_time < 30,
         start_time >= 0,
         start_time < 12) |>
  ggplot(aes(x = start_time)) +
  geom_histogram(
    aes(y = after_stat(count / nrow(last_call))),
    color = "blanchedalmond",
    binwidth = 0.5,
    boundary = 0
  ) + 
  geom_vline(xintercept = 10, color = "red", linewidth = 2) +
  scale_x_continuous(breaks = seq(0, 30, 0.5)) +
  theme_bw()

# so 2 hour shifts back saves like 20% of all calls that are cleared from 6-8
# but loses 20% of all calls that start from 10-12
# again dont know whats scheduled or not
# if u shift it back do u have same issues


# distribution of clear times after 6pm that start during 10-6 shift
last_call |>
  ggplot(aes(x = start_time)) +
  geom_histogram(binwidth = 1, boundary = 0, color = "white") +
  scale_x_continuous(breaks = seq(0, 30, 1)) +
  theme_bw()


last_call |>
  ggplot(aes(x = start_time)) +
  geom_histogram(
    aes(y = after_stat(count / nrow(last_call))),
    color = "blanchedalmond",
    binwidth = 1,
    boundary = 0
  ) + 
  scale_x_continuous(breaks = seq(0, 30, 1)) +
  theme_bw()


last_call |>
  filter(
    clear_time < 30
  ) |>
  ggplot(aes(x = clear_time)) +
  geom_histogram(
    aes(y = after_stat(count / nrow(last_call))),
    color = "blanchedalmond",
    binwidth = 1,
    boundary = 0
  ) + 
  scale_x_continuous(breaks = seq(0, 30, 1)) +
  theme_bw()
  

#   after_6     n      mean_start median_start  mean_duration  median_duration
#   <lgl>     <int>      <dbl>        <dbl>         <dbl>           <dbl>
#  1 FALSE     265       11.7         11.8          3.72            3.71
#  2 TRUE      241       15.8         15.7          5.26            4.80


# why are the calls ending after 6 taking so much longer? cant look at traffic
# should look at proportion of destinations 
# if theyre going to burlington more proportionately for the after 6 clear times
# then they are going to burlington more later in day


destination_durations <- last_call6 |>
  mutate(
    city_clean = `Disposition Destination City Name (eDisposition.04)` |>
      str_squish() |>
      str_remove(regex("^(city|village|town)\\s+of\\s+", ignore_case = TRUE)) |>
      str_to_title()
  ) |>
  group_by(city_clean,
           after_6) |>
  summarise(
    n = n(),
    mean_start = mean(start_time, na.rm = TRUE),
    median_start = median(start_time, na.rm = TRUE),
    mean_duration = mean(duration_hours, na.rm = TRUE),
    median_duration = median(duration_hours, na.rm = TRUE)
  ) |>
  ungroup()


cities_with_2 <- destination_durations |>
  count(city_clean) |>
  filter(n == 2)

more_than_3 <- destination_durations |>
  filter(city_clean %in% cities_with_2$city_clean,
         n >= 3) |>
  group_by(city_clean) |>
  summarise(
    mean_before = mean_duration[!after_6],
    mean_after = mean_duration[after_6],
    mean_diff = mean_after - mean_before
  )

mean(more_than_3$mean_diff)


destination_durations |>
  ggplot() +
  geom_tile(aes(x = round(start_time), y = city_clean, fill = duration_hours)) +
  scale_fill_viridis_c(option = "C") + 
  theme_bw()


# q3
# rarely start a transfer after 6pm - but crew is willing to go
# i dont think these are wait and returns?
last_call |>
  filter(start_time >= 18) |>
  summarise(n = n())
# data says 52/506 so... not nothing

# q4
# money. makes sense idk what other analysis i can do

# q5 
# we didnt explain well enough we already accounted for distance, so idk
# maybe can look into type of call but that got us nowhere in the past?


# again, not really surely with the data we have to filter out what we dont want
# (scheduled, out of shift but crew willing, wait and return)

# interesting that sometimes the median is much bigger for after 6 but means are
# the same for clearing before and after 6

# calls that clear after 6, even going to the same locations in certain instances
# on average, take longer and start later (are these associated?) cant really look
# at traffic

dest_delay <- last_call6 |>
  mutate(
    city_clean = `Disposition Destination City Name (eDisposition.04)` |>
      str_squish() |>
      str_remove(regex("^(city|village|town)\\s+of\\s+", ignore_case = TRUE)) |>
      str_to_title()
  ) |>
  group_by(city_clean) |>
  mutate(
    expected_duration = median(duration_hours, na.rm = TRUE),
    excess_duration = duration_hours - expected_duration
  ) |>
  ungroup()

#
dest_delay |>
  filter(excess_duration < 8) |>
  ggplot(aes(x = factor(after_6),
             y = excess_duration)) +
  geom_boxplot() +
  theme_bw()





