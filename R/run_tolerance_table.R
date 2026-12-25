source("R/tables.R")
tt <- make_tolerance_table()
write.csv(tt, "results/tolerance_factors.csv", row.names = FALSE)
print(tt)
