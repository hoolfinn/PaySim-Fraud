library(tidyverse)

library(pROC) # for AUC calculations
library(PRROC) # for Precision-Recall curve calculations

set.seed(28)

# 1 time ------------------------------------------------------------------


system.time({
  pay_sim_raw <- read_csv("data/PS_20174392719_1491204439457_log.csv.zip", 
                          trim_ws = T,
                          col_types = cols(
                            step = col_integer(),
                            type = col_character(),
                            amount = col_double(),
                            nameOrig = col_character(),
                            oldbalanceOrg = col_double(),
                            newbalanceOrig = col_double(),
                            nameDest = col_character(),
                            oldbalanceDest = col_double(),
                            newbalanceDest = col_double(),
                            isFraud = col_integer(),
                            isFlaggedFraud = col_integer()
                          )
  )
})  # 168.90s ~ 2mins 48
# 141.35s no extra col
# 78.47s ??

getwd()

pay_sim_raw %>%
  saveRDS(., "data/PaySim.RDS")



# system.time({unzip("../data/PS_20174392719_1491204439457_log.csv.zip", exdir = "../data")})  # 12.94s

N <- as.integer(
  R.utils::countLines("../data/PS_20174392719_1491204439457_log.csv")
  
) - 1L  # not including column header line

N <- as.integer(
  R.utils::countLines("../data/PS_20174392719_1491204439457_log.csv")
  
) - 1L  # 6362620

N <- 6362620L

N_preview <- round(N * 0.1, digits = 0)  # num rows to read in initially

# system.time({
pay_sim_preview <- read_csv("data/PS_20174392719_1491204439457_log.csv.zip",   # ../
                            n_max = N_preview,
                            trim_ws = T,
                            progress = F
) %>%
  rename(orig_name = nameOrig,
         orig_old_bal = oldbalanceOrg,
         orig_new_bal = newbalanceOrig,
         dest_name = nameDest,
         dest_old_bal = oldbalanceDest,
         dest_new_bal = newbalanceDest,
         is_fraud = isFraud)
# })  # 17.71s

attr(pay_sim_preview, "spec") <- NULL

pay_sim_preview %>%
  saveRDS(., "data/PaySim_10pct.RDS")

pay_sim_preview <- readRDS("data/PaySim_10pct.RDS")

pay_sim_preview <- pay_sim_raw %>%
  filter(step <= 24)

pay_sim_preview %>%
  saveRDS(., "data/PaySim_day1.RDS")


# training data -----------------------------------------------------------

pay_sim_3 <- pay_sim_raw %>%
  mutate(day = floor((step - 1)/24)) %>%
  filter(day >= 16, day <= 29)

pay_sim_3 %>%
  saveRDS(., "data/PaySim-phase3.RDS")


# import ------------------------------------------------------------------

pay_sim_preview <- as_tibble(readRDS("data/PaySim-phase3.RDS")) 



# raw ---------------------------------------------------------------

system.time({
  pay_sim_raw <- as_tibble(readRDS("data/PaySim.RDS")) %>%
    rename(orig_name = nameOrig,
           orig_old_bal = oldbalanceOrg,
           orig_new_bal = newbalanceOrig,
           dest_name = nameDest,
           dest_old_bal = oldbalanceDest,
           dest_new_bal = newbalanceDest,
           is_fraud = isFraud)
})  # 16.02

pay_sim_raw <- pay_sim_raw %>%
  arrange(step) %>%
  rename(orig_name = nameOrig,
         orig_old_bal = oldbalanceOrg,
         orig_new_bal = newbalanceOrig,
         dest_name = nameDest,
         dest_old_bal = oldbalanceDest,
         dest_new_bal = newbalanceDest,
         is_fraud = isFraud)

lookup_hour %>%
  ggplot(., aes(x = step, y = fraud_frac_hour)) +
  geom_bar(stat = "identity")

pay_sim_preview_enriched %>%
  select(is_fraud, isFlaggedFraud) %>%
  table(., useNA = "ifany")

pay_sim_raw %>%
  select(is_fraud, isFlaggedFraud) %>%
  table(., useNA = "ifany")


pay_sim_preview_enriched %>%
  select(type, dest_account_type) %>%
  table(., useNA = "ifany")



# enrich ------------------------------------------------------------------

# * CASH-IN is the process of increasing the balance of account by paying in cash to a merchant.
# * CASH-OUT is the opposite process of CASH-IN, it means to withdraw cash from a merchant which decreases
# the balance of the account.
# * DEBIT is similar process than CASH-OUT and involves sending the money from the mobile money service
# to a bank account.
# * PAYMENT is the process of paying for goods or services to merchants which decreases the balance of the account
# and increases the balance of the receiver.
# * TRANSFER is the process of sending money to another user of the service through the mobile money platform.


# old + amount != new
# night_trxn = if
# pct change in balance

# time between transfer and cash out
# cash out amount = transfer amount
# num transactions by account

# no balance for merchants NA coded as 0
# no frauds for certain trxn types
# potentially multpile currencies

# hour remove block missings
# err potentially xr?

# Under-sampling, Over-sampling (and the famous SMOTE technique)
# blagging https://pdfs.semanticscholar.org/a8ef/5a810099178b70d1490a4e6fc4426b642cde.pdf
# novelty or outlier detection

# filter(step <= 34) %>%  # when looking at 10pct

pay_sim_preview_enriched <- pay_sim_preview %>%
  mutate(trxn_id = str_c(as.character(step), orig_name, dest_name, amount, sep = ";"),
         is_fraud = factor(is_fraud, 
                           levels = c(1, 0), 
                           labels = c("Fraud", "Not_fraud")),
         orig_account_type = str_sub(orig_name, start = 1, end = 1),
         dest_account_type = str_sub(dest_name, start = 1, end = 1),
         is_full_cash_out = if_else(type == "CASH_OUT" & orig_new_bal == 0 & orig_old_bal > 0, T, F),
         orig_bal_err = orig_old_bal - amount - orig_new_bal,
         dest_bal_err = dest_old_bal + amount - dest_new_bal,
         orig_xr = abs(orig_new_bal - orig_old_bal) / amount,
         dest_xr = abs(dest_new_bal - dest_old_bal) / amount,
         orig_bal_missing = if_else(orig_new_bal == 0 & orig_old_bal == 0, T, F),
         dest_bal_missing = if_else(dest_new_bal == 0 & dest_old_bal == 0, T, F),
         orig_bal_pct_chng = (orig_new_bal - orig_old_bal) / orig_old_bal,
         dest_bal_pct_chng = (dest_new_bal - dest_old_bal) / dest_old_bal,
         hour = (step - 1) - (24 * floor((step - 1)/24)),
         day = floor((step - 1)/24)+ 1) %>%
  mutate(hour_sin = sin(2 * pi * hour / 24),
         hour_cos = cos(2 * pi * hour / 24))

lookup_hour <- pay_sim_preview_enriched %>%
  count(is_fraud, hour) %>%
  complete(., is_fraud, hour) %>%
  replace_na(., replace = list(n = 0L)) %>%
  spread(key = is_fraud, value = n) %>%
  mutate(n = `Not_fraud` + `Fraud`,
         fraud_frac_hour = `Fraud` / (`Fraud` + `Not_fraud`))

pay_sim_preview_enriched <- pay_sim_preview_enriched %>%
  inner_join(., {
    lookup_hour %>% select(hour, fraud_frac_hour)
    }, by = "hour")

# length(unique(pay_sim_preview_enriched$trxn_id))

# plots -------------------------------------------------------------------

pay_sim_preview_enriched %>%
  ggplot(., aes(x = type, y = amount)) + 
  geom_boxplot() + 
  facet_grid(is_fraud ~ ., scales = "free_y") +
  scale_y_log10()

# errs
pay_sim_preview_enriched %>%
  ggplot(., aes(x = orig_account_type, y = orig_bal_err)) + 
  geom_boxplot() + 
  facet_grid(is_fraud ~ ., scales = "free_y") 

pay_sim_preview_enriched %>%
  ggplot(., aes(x = dest_account_type, y = dest_bal_err)) + 
  geom_boxplot() + 
  facet_grid(is_fraud ~ ., scales = "free_y") 


pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  ggplot(., aes(x = type, y = dest_bal_err)) + 
  geom_boxplot() + 
  facet_grid(is_fraud ~ .)


# counts
pay_sim_preview %>%
  count(step, is_fraud) %>%
  ggplot(., aes(x = step, y = n, fill = as.factor(is_fraud))) +
  geom_bar(stat = "identity") +
  scale_x_continuous(breaks = scales::pretty_breaks()) + 
  facet_grid(is_fraud ~ ., scales = "free_y")

pay_sim_preview %>%
  group_by(step, is_fraud) %>%
  summarise(sum_amount = sum(amount),
            sd_amount = sd(amount),
            max_amount = max(amount)) %>%
  ggplot(., aes(x = step, y = sum_amount, fill = as.factor(is_fraud))) +
  geom_bar(stat = "identity") +
  scale_x_continuous(breaks = scales::pretty_breaks()) + 
  facet_grid(is_fraud ~ ., scales = "free_y") +
  scale_y_log10()


pay_sim_preview %>%
  group_by(step, is_fraud) %>%
  summarise(sum_amount = sum(amount),
            sd_amount = sd(amount),
            max_amount = max(amount)) %>%
  ggplot(., aes(x = step, y = sum_amount, fill = as.factor(is_fraud))) +
  geom_bar(stat = "identity") +
  scale_x_continuous(breaks = scales::pretty_breaks()) + 
  facet_grid(is_fraud ~ ., scales = "free_y") +
  scale_y_log10()



# day ---------------------------------------------------------------------

pay_sim_raw %>%
  mutate(day = floor((step - 1)/24)) %>%
  count(day, is_fraud) %>%
  ggplot(., aes(x = day, y = n, fill = as.factor(is_fraud))) +
  geom_bar(stat = "identity") +
  scale_x_continuous(breaks = scales::pretty_breaks()) + 
  facet_grid(is_fraud ~ ., scales = "free_y") +
  scale_y_log10()

pay_sim_raw %>%
  mutate(day = floor((step - 1)/24)) %>%
  filter(day >= 16 & day <= 29) %>%
  nrow



# type --------------------------------------------------------------------

pay_sim_preview_enriched %>%
  filter(type == "TRANSFER") %>%
  sample_n(100) %>%
  View

pay_sim_preview_enriched %>%
  filter(type == "CASH_OUT") %>%
  sample_n(100) %>%
  View

pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  sample_n(35) %>%
  View

# error -------------------------------------------------------------------


pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  filter(abs(orig_bal_err) > 1 & abs(dest_bal_err) > 0) %>%
  sample_n(1000) %>%
  # mutate(orig_bal_err_t = log10(orig_bal_err + 1) - 1) %>%
  ggplot(., aes(x = orig_bal_err, y = dest_bal_err, colour = is_fraud)) + 
  geom_point(alpha = 0.1) +
  scale_colour_manual(values = c("blue", "red")) + 
  facet_grid(is_fraud ~ type)



# size --------------------------------------------------------------------

pay_sim_preview_enriched %>%
  ggplot(., aes(x = type, y = amount)) + 
  geom_boxplot() + 
  facet_grid(is_fraud ~ .) +
  scale_y_log10()


# XR ----------------------------------------------------------------------

pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  filter(orig_xr != 1 & dest_xr != 1) %>%
  sample_n(1000) %>%
  ggplot(., aes(x = 1 / orig_xr, y = dest_xr)) +
  facet_grid(is_fraud ~ .) +
  geom_point(alpha = 0.1)



# missing balance ---------------------------------------------------------

pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  select(orig_bal_missing, dest_bal_missing, type, is_fraud) %>%
  table(., useNA = "ifany")




# simple model ------------------------------------------------------------



pay_sim_train <- pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  select(trxn_id, amount, is_fraud, type,
         # orig_bal_pct_chng, orig_xr,
         orig_bal_err, orig_bal_missing, 
         # dest_bal_pct_chng, dest_xr,
         dest_bal_err, dest_bal_missing, 
         is_full_cash_out, fraud_frac_hour  # hour, day
         ) %>%
  sample_n(10000) 

library(caret)

myFolds <- createFolds(pay_sim_train$is_fraud, k = 5)

# myControl <- trainControl(
#   method = "cv", number = 10,
#   summaryFunction = twoClassSummary,
#   classProbs = TRUE, # Super important!
#   verboseIter = TRUE
# )

myControl <- trainControl(
  summaryFunction = prSummary,  # twoClassSummary
  classProbs = TRUE,
  verboseIter = TRUE,
  savePredictions = T,
  index = myFolds
)

# myGrid <- expand.grid(
#   alpha = 0:1,
#   lambda = seq(0.0001, 0.1, length = 10)
# )



# system.time({
#   model <- train(is_fraud ~ .,
#                  data = paysim_train,
#                  method = "ranger"
#   )
# })  # 292.66
# 
# colSums(is.na(paysim_train))


# system.time({
#   model <- train(is_fraud ~ ., 
#                  paysim_train, method = "ranger",
#                  tuneGrid = myGrid, trControl = myControl)
# })

# plot(model)
# 
# p <- predict(model, test, type = "response")


# glmnet ------------------------------------------------------------------



system.time({
  model_glmnet <- train(
    is_fraud ~ .,
    data = pay_sim_train,
    metric = "ROC",
    method = "glmnet",
    tuneGrid = expand.grid(
      alpha = 0:1,
      lambda = seq(0.0001, 0.1, length = 10)  # 0:10/10
    ),
    trControl = myControl,
    preProcess = c("center", "scale")
  )
})  # 41.50  10k
# 100k 8.34  411.74s

# plot(model_glmnet)

confusionMatrix(model_glmnet, "average")

varImp(model_glmnet) %>%
  ggplot(data, mapping = NULL,
         top = dim(data$importance)[1])

p_glmnet <- predict(model_glmnet$finalModel, data = pay_sim_test, 
                    type = "response", newx = data.matrix(pay_sim_test))


Sys.time()
system.time({
  model_glmnet_full <- train(
    is_fraud ~ .,
    data = train_full,
    metric = "ROC",
    method = "glmnet",
    trControl = myControl,
    preProcess = c("zv", "center", "scale", "pca"),
    importance = 'impurity'
  )
})  # 
Sys.time()
beepr::beep()


# Ranger ------------------------------------------------------------------

library(ranger)

system.time({
  model_rf_pr <- train(
    is_fraud ~ .,
    data = {pay_sim_train %>% select(-trxn_id)},
    metric = "AUPRC",
    method = "ranger",
    trControl = myControl,
    preProcess = c("zv", "center", "scale"),
    importance = 'impurity'
  )
})  # 44.47s 10k
beepr::beep()
# 559.0s 100k
# 1924


# confusionMatrix(model_rf)
confusionMatrix(model_rf, "average")  
confusionMatrix(model_rf_pr, "average", mode = "prec_recall")  

# model_rf$pred %>%
#   as_tibble() %>%
#   count(pred, obs)

pay_sim_train %>%
  count(is_fraud) 

# rf_imp <- varImp(model_rf)[[1]] %>%
#   rownames_to_column()
# 
# rf_imp %>%
#   ggplot(., aes(x = rowname, y = Overall))

varImp(model_rf_pr) %>%
  ggplot(., mapping = NULL,
             top = dim(.$importance)[1])

# pay_sim_train %>%
#   select(dest_bal_missing, is_fraud) %>%
#   table(., useNA = "ifany")



# full set ----------------------------------------------------------------

train_full <- pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  select(eval(names(pay_sim_train))) %>%
  select(-trxn_id)

nearZeroVar(train_full, names = T)

Sys.time()
system.time({
  model_rf_full <- train(
    is_fraud ~ .,
    data = train_full,
    metric = "ROC",
    method = "ranger",
    trControl = myControl,
    preProcess = c("zv", "center", "scale"),
    importance = 'impurity'
  )
})  # 4207.45
Sys.time()
beepr::beep()

confusionMatrix(model_rf_full, "average")  

varImp(model_rf_full) %>%
  ggplot(., mapping = NULL,
         top = dim(.$importance)[1])

model_rf_full[["results"]]["ROC"] %>%
max()



# test --------------------------------------------------------------------

pay_sim_test_rf <- pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  select(eval(names(pay_sim_train))
  ) %>%
  # anti_join(pay_sim_train, by = "trxn_id")
  sample_n(100000) %>%
  mutate(typeTRANSFER = if_else(type == "TRANSFER", T, F),
         orig_bal_missingTRUE = if_else(orig_bal_missing == T, T, F),
         dest_bal_missingTRUE = if_else(dest_bal_missing == T, T, F),
         is_full_cash_outTRUE = if_else(is_full_cash_out == T, T, F)) 
# %>%
#   select(eval(model_rf_full[["finalModel"]][["forest"]][["independent.variable.names"]]))


p <- predict(object = model_rf$finalModel, 
             data = pay_sim_test_rf[model_rf[["finalModel"]][["forest"]][["independent.variable.names"]]],
             type = "response",
             seed = 28)

summary(p$predictions)

library(caTools)
colAUC(p$predictions, pay_sim_test_rf[["is_fraud"]], plotROC = T)

preds <- model_rf[["pred"]] %>%
  as_tibble() %>%
  select(pred, Fraud, Not_fraud) %>%
  mutate(sump = Fraud + Not_fraud) %>%
  group_by(pred) %>%
  summarise(min_fraud = min(Fraud),
            max_fraud = max(Fraud),
            mean_fraud = mean(Fraud),
            min_nf = min(Not_fraud),
            max_nf = max(Not_fraud),
            mean_nf = mean(Not_fraud),
            tot = mean(sump))

p_class <- ifelse(p$predictions[,1] > 0.28,
         "Fraud",
         "Not_fraud"
  )

confusionMatrix(p_class, pay_sim_test_rf[["is_fraud"]])


# gbm ---------------------------------------------------------------------

system.time({
  model_gbm <- train(
    is_fraud ~ .,
    data = pay_sim_train,
    metric = "ROC",
    method = "gbm",
    trControl = myControl
  )
}) # 14.53

confusionMatrix(model_gbm, "average")


# h20 ---------------------------------------------------------------------


library(h2o)

h2o.init()


predictors <- pay_sim_train %>%
  select(-trxn_id, -is_fraud) %>%
  names


pay_sim_h2o <- pay_sim_preview_enriched %>%
  filter(type %in% c("TRANSFER", "CASH_OUT")) %>%
  select(eval(names(pay_sim_train))) %>%
  select(-trxn_id)


system.time({
  model_h2o <- h2o.automl(
    x = predictors, y = "is_fraud", 
    training_frame = pay_sim_h2o, 
    nfolds = 5,
    seed = 28
  )
})


h2o.shutdown()


# resample ----------------------------------------------------------------

rs <- resamples(list(rf = model_rf, rf_pr = model_rf_pr))




# simulate ----------------------------------------------------------------

# Incoming transactions should have interarrival times following an exponential
# distribution with mean 1
# Only the code needs to be submitted for this part - Scores do not need to be
# submitted
# This part should be built with fewer than 20 lines of code (excluding comments)


interarrival_times <- rexp(1000, rate = 1)

plot(interarrival_times)
hist(interarrival_times)


pay_sim_test_rf_stream <- pay_sim_test_rf %>%
  sample_n(20) %>%
  mutate(ia_time = rexp(nrow(.), 1))

N_stream <- nrow(pay_sim_test_rf_stream)

for (i in seq_len(N_stream)) {
  
  
  
  ia_time <- pay_sim_test_rf_stream$ia_time[i]
  print(ia_time)
  Sys.sleep(ia_time)
  print(paste0("iter: ", as.character(i), " complete"))
}












