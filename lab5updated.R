cf.blue <- data.frame ( year = 2025:2029 ,outflow = c(300 ,0 ,0 ,0 ,0) , inflow = c (0 ,320 ,380 ,450 ,500) )

cf.red <- data.frame ( year = 2025:2029 , outflow = c(200 ,0 ,0 ,0 ,0) , inflow = c (0 ,300 ,350 ,400 ,450) )

returnsblue= cf.blue$inflow- cf.blue$outflow
returnsred= cf.red$inflow- cf.red$outflow
       
totalreturnsblue= sum(returnsblue)
totalreturnsred= sum(returnsred)
         
#The output shows blue chips with the total returns of 1350, are more profitable than red chips with the total return count of 1300

analyze.cf = function(cf) {cf.blue$returnsblue = cf.blue$inflow-cf.blue$outflow; return(cf)}
analyze.cf = function(cf) {cf.red$returnsred = cf.red$inflow-cf.red$outflow; return(cf)}
        

plot ( cf.blue$year, cf.blue$inflow - cf.blue$outflow , type ="l", col =" blue ")
plot ( cf.red$year, cf.red$inflow - cf.red$outflow , type ="l", col =" red ")                  


analyse.cf <- function ( cf , rate ) { cf$ return <- cf$ inflow - cf$ outflow; return ( cf )}

plot (analyse.cf (cf.blue ) [ ,c(" year "," return ") ] , type ="l", col=" blue ")
#lines(analyse.cf(cf.red) [ ,c(" year "," return ")], col="red")

analyse.cf (cf.blue,.01)
analyse.cf (cf.red,.03)


