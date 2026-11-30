library(stringr)
library(forcats)
library(readxl)
library(tidyverse)
library(forecast)
library(rjags)
library(coda)

setwd("C:\\*Directory Goes Here*")

data <- read_csv("yugioh-ccd-2025SEP12-163128.csv")

# data <- data %>%
#   mutate(
#     price = readr::parse_number(price)
#   )

data_clean <- data %>%
  rename(card_type = type) %>%
  mutate(
    price   = readr::parse_number(price),
    attack  = as.numeric(str_replace_all(attack,  "[^0-9.]", "")),
    defense = as.numeric(str_replace_all(defense, "[^0-9.]", "")),
    rank    = as.numeric(str_replace_all(rank,    "[^0-9.]", "")),
    card_type = factor(card_type),
    rarity = factor(rarity)
  ) %>%
  filter(price > 0, !is.na(card_type), !is.na(rarity)) %>%
  mutate(
    log_price = log(price),
    attack_z  = scale(attack),
    defense_z = scale(defense),
    rank_z    = scale(rank),
    log_price_c = log_price - mean(log_price),
    
    # THIS IS A PROBLEM AREA. EVERYTHING BEFORE WORKS FINE!!!
    # 🔴 IMPORTANT: lump rare categories
    rarity = fct_lump_min(factor(rarity), min = 30) %>%
      forcats::fct_relevel("C Common"),
    
    card_type = fct_lump_min(factor(card_type), min = 30),
    
    # 🔴 Standardize numeric predictors
    attack_z  = as.numeric(scale(attack)),
    defense_z = as.numeric(scale(defense)),
    rank_z    = as.numeric(scale(rank)),
    
    # 🔴 Center outcome
    log_price_c = log_price - mean(log_price)
  ) %>%
  drop_na(log_price_c, rarity, card_type, attack_z, defense_z, rank_z)

data_clean <- data_clean %>%
  mutate(
    card_type = droplevels(card_type),
    rarity = droplevels(rarity)
  )

sapply(data_clean[, c("rarity", "card_type")], nlevels)

#table(data_clean$rarity)

table(data_clean$card_type)

# summary(data_clean$card_type)
# summary(data_clean$price)
# 
# sum(data_clean$price > 0, na.rm = TRUE)

X <- model.matrix(
  ~ 0 + rarity + card_type + attack_z + defense_z + rank_z,
  data = data_clean
)

#table(data$type)

levels(fct_lump_min(factor(data$rarity), min = 30))

jags_data <- list(
  y = data_clean$log_price_c,
  X = X,
  N = nrow(data_clean),
  K = ncol(X)
)

model_string <- "
model {

  for (i in 1:N) {
    y[i] ~ dnorm(mu[i], tau)
    mu[i] <- alpha + inprod(X[i,], beta[])
  }

  # Centered outcome → simple prior
  alpha ~ dnorm(0, 1)

  for (k in 1:K) {
    beta[k] ~ dnorm(0, 1)   # stronger, stabilizing prior
  }

  sigma ~ dexp(1)
  tau <- pow(sigma, -2)

}
"

library(rjags)
library(coda)

jags_model <- jags.model(
  textConnection(model_string),
  data = jags_data,
  n.chains = 3,
  n.adapt = 1000
)

update(jags_model, 500)

samples <- coda.samples(
  model = jags_model,
  variable.names = c("alpha", "beta", "sigma"),
  n.iter = 1000
)

summary(samples)
effectiveSize(samples)
gelman.diag(samples)

qr(X)$rank
ncol(X)

alias(lm(log_price_c ~ X - 1, data = data_clean))

colSums(X == 0)
apply(X, 2, var)




temp <- data %>%
  rename(card_type = type)

table(temp$card_type)

temp2 <- temp %>%
  mutate(card_type = fct_lump_min(factor(card_type), min = 30))

table(temp2$card_type)

temp3 <- temp2 %>%
  filter(!is.na(price), price > 0)

table(temp3$card_type)

str(temp$price)
summary(temp$price)


data %>%
  rename(card_type = type) %>%
  summarise(
    n_na = sum(is.na(card_type)),
    levels = n_distinct(card_type)
  )

data %>%
  rename(card_type = type) %>%
  filter(!is.na(price), price > 0) %>%
  count(card_type)

data %>%
  rename(card_type = type) %>%
  mutate(price_num = as.numeric(str_replace_all(price, "[^0-9.]", ""))) %>%
  group_by(card_type) %>%
  summarise(
    n = n(),
    na_price = sum(is.na(price_num))
  )

data <- data %>%
  mutate(price = readr::parse_number(price))


data_clean <- data %>%
  rename(card_type = type) %>%
  mutate(
    price = readr::parse_number(price),
    attack = readr::parse_number(attack),
    defense = readr::parse_number(defense),
    rank = readr::parse_number(rank)
  ) %>%
  filter(price > 0, !is.na(card_type), !is.na(rarity)) %>%
  mutate(
    log_price = log(price),
    attack_z = scale(attack)[,1],
    defense_z = scale(defense)[,1],
    rank_z = scale(rank)[,1]
  )


str(data$price)
class(data$price)
summary(data$price)


data %>%
  mutate(price_num = as.numeric(str_replace_all(as.character(price), "[^0-9.]", ""))) %>%
  group_by(type) %>%
  summarise(
    n = n(),
    na_price = sum(is.na(price_num)),
    pct_na = mean(is.na(price_num))
  )


data %>%
  rename(card_type = type) %>%
  filter(price > 0) %>%
  count(card_type)

sum(data$price > 0, na.rm = TRUE)
sum(is.na(data$price))
class(data$price)


data_clean2 <- data %>% rename(card_type = type) %>%
  filter(!is.na(card_type)) %>% 
  mutate(card_type = fct_lump_min(factor(card_type), min = 30) %>% 
           forcats::fct_relevel(levels(.)[1])) %>%
  drop_na(card_type) %>% mutate(card_type = droplevels(card_type))

summary(data_clean2$card_type)


data_clean2 <- data %>%
  rename(card_type = type) %>%
  filter(!is.na(card_type)) %>%
  mutate(
    card_type = fct_lump_min(factor(card_type), min = 30)
  )

data_clean2$card_type <- relevel(data_clean2$card_type, ref = "MONSTER")


data %>%
  rename(card_type = type) %>%
  mutate(price_num = readr::parse_number(price)) %>%
  group_by(card_type) %>%
  summarise(
    n = n(),
    na_price = sum(is.na(price_num)),
    pct_na = mean(is.na(price_num))
  )


data_clean <- data %>%
  rename(card_type = type) %>%
  mutate(
    price   = readr::parse_number(price),
    attack  = as.numeric(str_replace_all(attack,  "[^0-9.]", "")),
    defense = as.numeric(str_replace_all(defense, "[^0-9.]", "")),
    rank    = as.numeric(str_replace_all(rank,    "[^0-9.]", "")),
    card_type = factor(card_type),
    rarity = factor(rarity)
  ) %>%
  filter(price > 0, !is.na(card_type), !is.na(rarity)) %>%
  mutate(
    log_price = log(price),
    attack_z  = scale(attack),
    defense_z = scale(defense),
    rank_z    = scale(rank),
    log_price_c = log_price - mean(log_price)
  )

summary(data_clean$card_type)

