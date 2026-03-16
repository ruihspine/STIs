library(BAPC)

help(BAPC)

require(INLA)
data(FemLCSweden)
data(FemPYSweden)
data(whostandard)

lc_sweden <- APCList(FemLCSweden, FemPYSweden, gf=5)

result <- BAPC(lc_sweden, predict=list(npredict=10, retro=TRUE),
               secondDiff=FALSE, stdweight=whostandard[6:17,2], verbose=FALSE)



plotBAPC(result, scale=10^5, type = 'ageStdRate', showdata = TRUE)
