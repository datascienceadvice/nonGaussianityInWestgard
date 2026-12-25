source("R/tables.R")
t1 <- make_table1()
write.csv(t1, "results/table1.csv", row.names = FALSE)
print(t1, row.names = FALSE)
