set.seed(123)

des <- expand.grid(a = 0:1, b = 0:1, 
                   c = 0:1, d = 0:1)

helicopter <- des |>
  filter((a + b + c) %% 2 == d) |>
  slice(rep(row_number(), 4)) |>
  slice_sample(prop = 1) |>
  mutate(trial = row_number(),
         time = NA_real_) |>
  select(trial, a, b, c, d, time)

write.csv(helicopter, "helicopter.csv", row.names = FALSE)

helicopter <- read.csv("helicopter_completed.csv")
