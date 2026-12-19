# using volcano dataset
data <- volcano

# with TDA
## triangulation filtration
x <- PersistenceGrid(
  filtration = "triangulation",
  engine = "TDA",
  library = "GUDHI",
  max_dimension = 1,
  sublevel = TRUE
)
result <- compute_persistence(x, data)
as.data.frame(result)

# with ripserr
## cubical filtration
x <- PersistenceGrid(
  filtration = "cubical",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 1000,
  sublevel = TRUE
)
result <- compute_persistence(x, data)
as.data.frame(result)
