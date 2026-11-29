library(earth)
library(dplyr)

fia <- read.csv("./Data/fia_model.csv")



idx   <- sample(nrow(fia), 0.8 * nrow(fia))
train <- fia[idx, ]
test  <- fia[-idx, ]

start_time <- Sys.time()
# --- 4. Fit MARS ---
mars_gcv <- earth(
  tree_height ~ .,
  data    = train,
  degree  = 2,          # allow 2-way interactions
  pmethod = "backward", # prune by GCV (default)
  penalty = 3,          # GCV knot penalty d; earth uses 3 when degree > 1
  nk      = 50,          # max terms in forward pass before pruning
  fast.k= 20
)

end_time <- Sys.time()

time_taken <- end_time - start_time



time_taken
summary(mars_gcv)

