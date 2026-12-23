library(phreng)

# full registry (data frame)
registered_couplings()
# filtered registry
registered_couplings(category = "coordinates", data_class = "matrix")

# internal keys
couplings(engine = "ripserr", filtration = "vietoris_rips")
couplings(filtration = "lower_star")

# full registry (tree diagram), returns keys
keys <- show_couplings(category = "grid")
keys

# errors and empty results
try(couplings(category = 1))
couplings(category = "phalse")
