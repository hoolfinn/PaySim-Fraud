
system.time({
  pay_sim_raw <- read_csv("../data/PS_20174392719_1491204439457_log.csv.zip", 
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
                            isFlaggedFraud = col_skip()
                          )
  )
})  # 168.90s ~ 2mins 48
# 141.35s no extra col

getwd()

pay_sim_raw %>%
  saveRDS(., "data/PaySim.RDS")

