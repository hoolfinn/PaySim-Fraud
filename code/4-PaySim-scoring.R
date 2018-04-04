# title: "PaySim Fraud scoring simulation"
# author: "Finn Hoolahan"
# date: "2018-04-03"

# Script to build a simple streaming application which takes transactions one by one from
# a given dataset and then classifies them as fraudulent/not-fraudulent using the random forest model


# setup -------------------------------------------------------------------

library(tidyverse)
library(caret)

set.seed(28)


# import data and model ---------------------------------------------------

pay_sim_test <- readRDS("data/PaySim_test.RDS") %>%
  as_tibble(.)

model_rngr <- readRDS("data/model_rngr.RDS")


# interarrival distribution ----------------------------------------------------------------

# Incoming transactions should have interarrival times following an exponential
# distribution with mean 1

interarrival_times <- rexp(1000, rate = 1)
qplot(interarrival_times)



# pre-process test data for model -----------------------------------------

pay_sim_test_rngr <- pay_sim_test %>%  
  mutate(typeTRANSFER = if_else(type == "TRANSFER", T, F),
         orig_bal_missingTRUE = if_else(orig_bal_missing == T, T, F),
         dest_bal_missingTRUE = if_else(dest_bal_missing == T, T, F),
         is_full_cash_outTRUE = if_else(is_full_cash_out == T, T, F))



# simulation -------------------------------------------------
# data is test data.frame
# N = number of transactions to sample from data


sim_stream <- function(data, N) {
  
  pay_sim_test_rngr_stream <- data %>%  
    sample_n(N) %>%  # sample N trxns
    arrange(step, trxn_id)
  
  for (i in seq_len(N)) {
    new_trxn <- pay_sim_test_rngr_stream[i,]
    
    p <- predict(object = model_rngr$finalModel, 
                 data = new_trxn[, model_rngr[["finalModel"]][["forest"]][["independent.variable.names"]]],
                 type = "response", seed = 28)
    
    p_class <- ifelse(p$predictions[,1] >= 0.5, "Fraud", "Not_fraud")
    names(p_class) <- new_trxn$trxn_id
    
    if (exists("results") == T) {
      results <- append(results, p_class)
    } else if (exists("results") == F) {
      results <- p_class
    }
    
    print(paste0("Transaction: ", as.character(i), " = ", p_class))
    
    ia_time <- rexp(n = 1, rate = 1)
    Sys.sleep(ia_time)  # wait for the next transaction
  }
  assign("sim_results", results, envir = .GlobalEnv)
}


# test simulation ---------------------------------------------------------

sim_stream(pay_sim_test_rngr, 10)


# Results -----------------------------------------------------------------

table(sim_results)

