source("Desktop/statlearning/assignment10/exploremv.pck")
install.packages("tourr")
library(tcltk)
gui.orth()

my_matrix <- matrix(c(1,2,3,4,5,6), nrow=2, byrow=TRUE)
orthogonalize(my_matrix)e