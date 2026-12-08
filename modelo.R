# Run from the repository root with Rscript modelo.R.
# This recreates the simulated stockout example from https://github.com/Athospd/hmm.

library(tidyverse)
library(depmixS4)

set.seed(1)

# The original repository's simulation has one long series but the model also
# needs store and price columns. Make independent store-by-SKU sequences so the HMM knows
# where each sequence starts and can use both covariates.
n_days <- 500
transicao_oos <- matrix(c(0.998, 0.002,
                          0.012, 0.988), nrow = 2, byrow = TRUE)
transicao_promocao <- matrix(c(0.999, 0.001,
                               0.010, 0.990), nrow = 2, byrow = TRUE)

simula_state <- function(n, transition) {
  state <- integer(n)
  state[1] <- 0L
  for (i in 2:n) {
    state[i] <- rbinom(1, 1, transition[state[i - 1] + 1, 2])
  }
  state
}

dados <- expand_grid(
  loja = factor(paste0("loja", 1:3)),
  sku = factor(paste0("sku", 1:3)),
  dia = seq_len(n_days)
) %>%
  arrange(loja, sku, dia) %>%
  group_by(loja, sku) %>%
  mutate(
    oos = simula_state(n(), transicao_oos),
    preco = runif(n(), 8, 15) * (1 + 0.08 * sin(2 * pi * dia / 30)),
    has_promotion = simula_state(n(), transicao_promocao),
    tickets = rpois(
      n(),
      lambda = exp(2.2 + 0.2 * as.integer(sku) -
                     0.8 * log(preco / mean(preco)) +
                     0.7 * has_promotion - 3.2 * oos)
    )
  ) %>%
  ungroup()

glimpse(dados)

# Each store-by-SKU group is one sequence. The hidden state is shared across groups;
# SKU and store can affect the transition probabilities as in the original.
ntimes <- rep(n_days, nlevels(interaction(dados$loja, dados$sku)))

mod <- depmix(
  response = tickets ~ sku + has_promotion + log(preco / mean(preco)),
  transition = ~ sku + loja,
  data = dados,
  nstates = 2,
  family = poisson(),
  ntimes = ntimes
)

fm <- fit(mod, verbose = FALSE)
print(summary(fm))

# State numbers are arbitrary. Label the state with the lower observed mean
# ticket count along the Viterbi path as stockout, then compare with simulation truth.
state_means <- dados %>%
  mutate(state = posterior(fm, type = "viterbi")$state) %>%
  summarise(mean_tickets = mean(tickets), .by = state)
stockout_state <- state_means$state[which.min(state_means$mean_tickets)]

dados_com_predicoes <- dados %>%
  mutate(oos_pred = as.integer(
    posterior(fm, type = "viterbi")$state == stockout_state
  ))

print(count(dados_com_predicoes, oos, oos_pred) %>%
        pivot_wider(names_from = oos_pred, values_from = n,
                    names_prefix = "pred_", values_fill = 0))
