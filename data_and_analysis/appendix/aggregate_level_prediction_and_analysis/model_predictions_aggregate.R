# =============================================================================
#  Ranking Model (Liu et al., 2025): predictions at the aggregate level
# =============================================================================
#  Part 1  Expected pair sum rank(A) + rank(not-A) over very many participants
#          (5 = logical aggregate ranking, no bias).

#  Part 2  % of sets with a logical aggregate ranking when each set is ranked by
#          n participants (Monte Carlo, random event sets from Beta distributions).
# =============================================================================
library(tidyverse)

# The 75 possible rankings of A, nA (not-A), B, nB, with the rank of each event
rankings    <- read_csv("ranking_orderings_75.csv", show_col_types = FALSE)
groups      <- map(str_split(rankings$ordering, ">"), \(l) str_split(l, "="))
rank_matrix <- as.matrix(rankings[, c("rank_A", "rank_nA", "rank_B", "rank_nB")])

# Probability of each of the 75 rankings for one participant
# (same formulas as PT_N_rank_model.R, computed with cumulative sums)
ranking_probs <- function(N, pA, pB, d) {
  p   <- (1 - 2 * d) * c(A = pA, nA = 1 - pA, B = pB, nB = 1 - pB) + d   # read-out noise
  pmf <- lapply(p, \(pp) dbinom(0:N, N, pp))   # P(count = 0, ..., N) for each event
  sapply(groups, \(g) {
    above <- NULL                              # P(higher-placed events have larger counts)
    for (level in g) {
      u <- Reduce(`*`, pmf[level])             # P(events at this place share count m)
      if (!is.null(above)) u <- u * above
      above <- c(rev(cumsum(rev(u)))[-1], 0)
    }
    sum(u)
  })
}

# Settings
Ns <- c(3, 5, 10, 15, 20, 25)# mental sample size
ds <- c(0, 0.15, 0.3)             # read-out noise
ns <- c(10, 20, 30, 40)     # participants per set (observed: 9 to 43)
n_iteration <- 1e4        # Monte Carlo iterations per set type, N and d

# Part 1: expected pair sum (three typical events per Beta distribution) -------
q <- c(0.25, 0.5, 0.75)
edge <- qbeta(q, 1, 10); mid <- qbeta(q, 10, 10)
part1 <- bind_rows(
  expand_grid(set_type = "impl + impl",     pA = edge,     pB = edge),
  expand_grid(set_type = "plau + plau",     pA = 1 - edge, pB = 1 - edge),
  expand_grid(set_type = "impl + plau",     pA = edge,     pB = 1 - edge),
  expand_grid(set_type = "indiff + indiff", pA = mid,      pB = mid)) |>
  expand_grid(d = ds, N = Ns) |>
  mutate(expected_pair_sum = pmap_dbl(list(N, pA, pB, d), \(N, pA, pB, d) {
    E <- colSums(ranking_probs(N, pA, pB, d) * rank_matrix)   # expected rank of each event
    E[["rank_A"]] + E[["rank_nA"]]
  }))
range(part1$expected_pair_sum)   # 5 to 5: no bias for any set, N or d

# Part 2: Monte Carlo ---------------------------------------------------------
set.seed(1)
k <- n_iteration

tasks <- bind_rows(
  tibble(
    set_type = "edge", pA = rbeta(k, 1, 10), pB = rbeta(k, 1, 10)
  ),
  tibble(
    set_type = "mid", pA = rbeta(k, 10, 10), pB = rbeta(k, 10, 10)
  )) |>
  expand_grid(d = ds, N = Ns)

one_iteration <- function(N, pA, pB, d) {
  pr <- ranking_probs(N, pA, pB, d)
  sapply(ns, \(n) {                                            # for each group size n:
    counts    <- rmultinom(1, n, pr)[, 1]                      # how many participants gave each ranking
    mean_rank <- colSums(counts * rank_matrix) / n             # mean rank of A, nA, B, nB
    r <- rank(mean_rank)                                       # aggregate ranking
    r[1] + r[2] == 5                                           # logical?
  })
}

set.seed(3)
tasks$logical <- pmap(list(tasks$N, tasks$pA, tasks$pB, tasks$d), one_iteration, .progress = TRUE)

part2 <- tasks |>
  mutate(n = list(ns)) |>
  unnest(c(n, logical)) |>
  group_by(set_type, n, d, N) |>
  summarise(pct_logical = round(100 * mean(logical), 1), .groups = "drop")

part2 |> pivot_wider(names_from = c(d, N), 
                     values_from = pct_logical, 
                     names_prefix = "d_N_") |>
  print(n = Inf, width = Inf)

write_csv(part2, "model_predictions_pct_logical.csv")

#plot predictions ----------------------------------------------------
plot_data <- part2 |>
  mutate(
    set_type = factor(
      set_type,
      levels = c("edge", "mid"),
      labels = c("Edge-event sets", "Mid-event sets")
    ),
    N = factor(N, levels = Ns),
    d = factor(d, levels = ds),
    probability = pct_logical / 100
  )

# Range across examined N and d settings at each participant group size
prediction_range <- plot_data |>
  group_by(set_type, n) |>
  summarise(
    lower = min(probability),
    upper = max(probability),
    .groups = "drop"
  )

# Endpoints for percentage labels
# Upper-right and lower-left endpoints
upper_endpoints <- prediction_range |>
  group_by(set_type) |>
  slice_max(upper, n = 1, with_ties = FALSE) |>
  ungroup()

lower_endpoints <- prediction_range |>
  group_by(set_type) |>
  slice_min(lower, n = 1, with_ties = FALSE) |>
  ungroup()

# Six line styles for N = 3, 5, 10, 15, 20, 25
N_styles <- setNames(
  c("solid", "52", "3111", "12", "8222", "4212"),
  as.character(Ns)
)

d_colours <- setNames(
  c("#0072B2", "#D55E00", "#009E73"),
  as.character(ds)
)

fig_predictions <- ggplot() +
  
  # Highlight the range
  geom_ribbon(
    data = prediction_range,
    aes(x = n, ymin = lower, ymax = upper),
    fill = "#DEE7EF"
  ) +
  
  # Emphasize its boundaries
  geom_line(
    data = prediction_range,
    aes(n, lower),
    colour = "#344A60", linewidth = .9, alpha = .7
  ) +
  geom_line(
    data = prediction_range,
    aes(n, upper),
    colour = "#344A60", linewidth = .9, alpha = .7
  ) +
  
  # Retain each individual parameter setting
  geom_line(
    data = plot_data,
    aes(
      n, probability,
      colour = d,
      linetype = N,
      group = interaction(N, d)
    ),
    linewidth = .45,
    alpha = .65
  ) +
  geom_point(
    data = plot_data,
    aes(n, probability, colour = d),
    size = .6, alpha = .6,
    show.legend = FALSE
  ) +
  
  # Label the range at the largest group size
  # Label the upper-right endpoint
  geom_text(
    data = upper_endpoints,
    aes(n, upper, label = scales::percent(upper, accuracy = .1)),
    hjust = 1, vjust = -.8,
    colour = "#344A60", size = 4.5
  ) +
  
  # Label the lower-left endpoint
  geom_text(
    data = lower_endpoints,
    aes(n, lower, label = scales::percent(lower, accuracy = .1)),
    hjust = 0, vjust = 1.6,
    colour = "#344A60", size = 4.5
  ) +
  
  facet_wrap(~ set_type, ncol = 2) +
  
  scale_colour_manual(
    values = d_colours,
    labels = function(x) paste0("d = ", x)
  ) +
  scale_linetype_manual(
    values = N_styles,
    labels = function(x) paste0("N = ", x)
  ) +
  scale_x_continuous(breaks = ns) +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::label_percent()
  ) +
  
  labs(
    x = "Number of participants per event set (n)",
    y = "Proportion of logical aggregate rankings",
    #title = "Range across examined parameter settings",
    colour = "Read-out noise",
    linetype = "Sample size of mental sampling per event"
  ) +
  guides(
    colour = guide_legend(
      order = 1, nrow = 1,
      title.position = "top",
      title.hjust = 0.5
    ),
    linetype = guide_legend(
      order = 2, nrow = 1,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  theme_bw(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank()
  )

fig_predictions

ggsave(
  "prediction_aggregate_ranking.pdf",
  plot = fig_predictions,
  width = 9,
  height = 6
)
