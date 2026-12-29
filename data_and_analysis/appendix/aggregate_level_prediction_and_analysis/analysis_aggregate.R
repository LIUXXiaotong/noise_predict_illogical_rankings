# =============================================================================
#  aggregate rankings (mean rank across participants) per event set
# =============================================================================
#  Aggregate ranking: the four events of a set ordered by their mean rank across
#  all participants who ranked that set. It is logical when each statement and
#  its negation sit at mirror positions (1 and 4, or 2 and 3).

#  Each pair consists of an affirmative statement + a negated statement
#  Bias of a pair = rank(affirmative statement) + rank(negated statement) - 5, averaged.
#    > 0: the pair as a whole is ranked as less probable;  < 0: as more probable.
#  The Ranking Model predicts a bias of 0 for every pair of items.
# =============================================================================
library(tidyverse)

# 1. Read data, remove excluded participants -----------------------------------------
excluded <- read_csv("exclusion_part3_IDs.csv")$id

data <- read_csv("result_ranking.csv") |>
  filter(!is.na(rank_1), !id %in% excluded) |>
  mutate(trial = row_number()) #gives every row, that is every individual ranking, its own number

# 2. One row per event with its rank (tied events share the average position) -------
events <- data |>
  select(trial, id, f00, rank_1:rank_4) |>                 # keep only what is needed
  pivot_longer(rank_1:rank_4, names_to = "place", values_to = "event") |>
  mutate(place = parse_number(place)) |>
  separate_rows(event, sep = "&") |>
  mutate(event = str_trim(event)) |>
  filter(!is.na(event), event != "_", event != "") |>
  group_by(trial) |> arrange(place, .by_group = TRUE) |> mutate(position = row_number()) |>
  group_by(trial, place) |> mutate(rank = mean(position)) |> ungroup() |>
  mutate(item     = str_remove(event, "_(pos|neg)$"),
         polarity = str_extract(event, "(pos|neg)$"), # pos = affirmative statement, neg = negated statement
         type     = str_extract(item, "^[a-z]+")) |>
  group_by(trial) |>
  filter(n() == 4, n_distinct(item) == 2) |>
  mutate(set_id   = paste(sort(unique(item)), collapse = " + "),
         set_type = paste(sort(type[!duplicated(item)]), collapse = " + ")) |>
  ungroup() |>
  select(trial, id, f00, set_type, set_id, event, item, polarity, type, place, rank) |>
  arrange(trial, place)

# 3. Aggregate ranking of each set ----------------------------------------------------
aggregate <- events |>
  group_by(set_type, set_id, item, event) |>
  summarise(mean_rank = mean(rank), n = n(), .groups = "drop") |>
  group_by(set_id) |>
  mutate(position = rank(mean_rank)) |>                 # position in the aggregate ranking
  group_by(set_id, item) |> mutate(pair_positions = sum(position)) |>
  group_by(set_type, set_id) |> arrange(mean_rank, .by_group = TRUE) |>
  summarise(n_participants = first(n),
            ranking = paste0(event,
                             c(if_else(diff(position) == 0, " = ", " > "), ""),
                             collapse = ""),
            logical = all(pair_positions == 5), .groups = "drop")

aggregate |>
  group_by(set_type) |>
  summarise(sets = n(), n_logical = sum(logical), percent_logical = round(100 * mean(logical), 1)) |>
  print()

# 4. Bias of each item, averaged per participant, tested against 0 --------------------
bias <- events |>
  group_by(trial, id, set_type, item, type) |>
  summarise(bias = sum(rank) - 5, .groups = "drop")

# Label each pair
bias_summary_data <- bias |>
  mutate(pair = if_else(set_type == "impl + plau", paste0(set_type, ": ", type, " pair"), set_type),
         pair = factor(pair,
                       levels = c("impl + impl",
                                  "plau + plau",
                                  "impl + plau: impl pair",
                                  "impl + plau: plau pair",
                                  "indiff + indiff"),
                       labels = c("Unlikely pairs in unlikely + unlikely sets",
                                  "Likely pairs in likely + likely sets",
                                  "Unlikely pairs in unlikely + likely sets",
                                  "Likely pairs in unlikely + likely sets",
                                  "Even-odds pairs in even-odds sets")))

# Figure: distribution of the bias, one panel per event-pair type
fig_bias <- bias_summary_data |>
  count(pair, bias) |>
  group_by(pair) |> mutate(share = n / sum(n)) |> ungroup() |>
  mutate(direction = case_when(bias == 0 ~ "logical (bias = 0)",
                               bias > 0  ~ "pair ranked as less probable",
                               TRUE      ~ "pair ranked as more probable")) |>
  ggplot(aes(factor(bias), share, fill = direction)) +
  geom_col() +
  scale_fill_manual(values = c("logical (bias = 0)" = "grey70",
                               "pair ranked as less probable" = "#D55E00",
                               "pair ranked as more probable" = "#0072B2")) +
  scale_y_continuous(labels = scales::percent) +
  facet_wrap(~ pair, ncol = 1) +
  theme_bw(11) + theme(legend.position = "top") +
  labs(x = "Bias = rank(positive event) + rank(negative event) - 5", 
       y = "Proportion of event pairs", 
       title = "Distribution of the bias for each event pair by event-pair type")

fig_bias 

#ggsave("bias_by_pair_type.pdf", fig_bias, width = 7, height = 9)

#####
#
#Because the four ranks of a ranking always sum to 10, 
#the biases of its two event pairs always sum to zero: whenever one pair is 
#placed too high, the other is placed equally too low. 
#This constraint determines what the distribution of biases can reveal. 
#In sets whose two pairs are of the same kind (two implausible pairs, 
#two plausible pairs, or two mid-event pairs), 
#every deviation of one pair is matched by an opposite deviation of a pair of the 
#same kind, so deviations in both directions are necessarily equally frequent; 
#these sets show how often event pairs deviate from their logical positions, 
#but not whether pairs of that kind deviate in a preferred direction. 
#In sets combining an implausible and a plausible pair, 
#the two pairs differ in kind, 
#so their deviations can be attributed to one kind of pair. 
#The Ranking Model predicts that the implausible pair is placed too low and too 
#high equally often. In the data, however, 
#it was placed too low in 22% of rankings and too high in only 6%.

impl_plau <- bias |> filter(set_type == "impl + plau", type == "impl") |>
  group_by(id) |> summarise(bias = mean(bias))
print(t.test(impl_plau$bias, mu = 0))

# item-level analysis, Holm-corrected
# test item by item, whether people consistently pushed that event pair too high or too low. 
# The ranking model predicts no item should be pushed either way.
item_bias <- bias |>
  group_by(item, type, id) |> summarise(bias = mean(bias), .groups = "drop") |>
  group_by(item, type) |>
  summarise(n = n(), mean_bias = mean(bias), p = t.test(bias)$p.value, .groups = "drop") |>
  mutate(p_holm = p.adjust(p, "holm")) |>
  arrange(mean_bias)
print(item_bias, n = Inf)
#five items clearly break the model (p_holm < .05)
#the signs follow the type
#All 6 plau items are negative (−0.02 to −0.09): plausible pairs tend to be ranked too high.
#5 of 6 impl items are positive (+0.02 to +0.11; only impl4 is slightly negative): implausible pairs tend to be ranked too low.

#The indiff items are spread on both sides (from −0.39 to +0.23). 
#but this is expected by design 
#Mid-event items only ever appear in mid-event sets, 
#paired with another mid-event item. In every such ranking, the two pairs’ biases add up to 0 (the seesaw). 
#So across all mid-event items, the positive and negative biases must cancel: if one item is pushed up, its partners are pushed down.

#write_csv(aggregate, "aggregate_rankings_per_set.csv")
#write_csv(item_bias, "item_bias.csv")
