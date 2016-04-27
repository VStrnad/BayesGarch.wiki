`install.packages("fGarch")`
`install.packages("tseries")`
`install.packages("bayesGARCH")`

`require("fGarch")`
`require("tseries")`
`require("bayesGARCH")`

`########## EXAMINATION OF CONSUMER STAPLES SECTOR`

`### Download the adjusted close values for Vanguard Consumer Staples ETF `
`### from January 1, 2005 to January 1, 2007. `

`consumer_staple_price<-get.hist.quote(instrument = "VDC", start= "2005-01-01", end = "2007-01-01", quote = "AdjClose")`

`### Convert these values into a vector`
`consumer_staple_price<-as.vector(consumer_staple_price)`

`### Convert the adjusted close values for this ETF into percent log return values in order`
`### to perform subsequent analyses. Note that the first value will be NA which`
`### will be removed.`

`consumer_staple_logR<- diff(log(consumer_staple_price), lag=1)`

`### Convert this into a vector in order to use with bayesGARCH function`
`consumer_staple_logR<-as.vector(consumer_staple_logR)`
`consumer_staple_logR<-consumer_staple_logR[!is.na(consumer_staple_logR)]`
`consumer_staple_logR<-100*consumer_staple_logR`


`### Perform an analysis using QMLE`
`consumer_staple_QMLE_Garch<-garchFit(data= consumer_staple_logR, cond.dist="QMLE")`


`### extract estimates and standard errors of a0, a1, b1`
`summary(consumer_staple_QMLE_Garch)`


`a_0_CS<-0.03003`
`a_0se_CS<-0.04825`
`a_1_CS<-0.03870`
`a_1se_CS<-0.03690`
`b_1_CS<-0.86119`
`b_1se_CS<-0.18967`



`### Perform the MCMC analysis of the posterior with 100,000 iterations`

`consumer_staple_Bayes_Garch<-bayesGARCH(consumer_staple_logR, control=list(l.chain=100000))`

`### Store the values of the 100,000 iterations in a table`
`results_CS_bayes<-as.matrix(consumer_staple_Bayes_Garch$chain1)`

`### Look at burn in period... Still need to do this`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_CS_bayes[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_CS_bayes[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_CS_bayes_final<-results_CS_bayes[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_CS_A0<-quantile(results_CS_bayes_final[,1],c(0.025,0.975))`
`mean(results_CS_bayes_final[,1])`
`#### CI= (0.0673, 0.2898)`
`### mean=0.18021`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_CS_A1<-quantile(results_CS_bayes_final[,2],c(0.025,0.975))`
`mean(results_CS_bayes_final[,2])`
`#### CI=(0.00745,0.17979)`
`### mean= 0.0746688`


`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_CS_B<-quantile(results_CS_bayes_final[,3],c(0.025,0.975))`
`mean(results_CS_bayes_final[,3])`

`#### CI= (0.0196,0.7231)`
`### mean= 0.3398`

`#### Save the QMLE estimates and standard errors for alpha0, alpha1, beta `
`### in order to use them to specify the priors for alpha0, alpha1, beta `
`alpha_values_CS<-c(a_0_CS,a_1_CS)`
`alpha_se_CS<-c(a_0se_CS,a_1se_CS)`
`beta_values_CS<-b_1_CS`
`beta_se_CS<-b_1se_CS`



`### Perform the MCMC analysis of the posterior with 100,000 iterations with`
`### the additional constraints on the priors described above`

`consumer_staple_Bayes_Garch_modified<-bayesGARCH(consumer_staple_logR, `
                                                 `control= list(l.chain=100000, mu.alpha=alpha_values_CS,Sigma.alpha= alpha_se_CS,`
                                                               `mu.beta=beta_values_CS, Sigma.beta= beta_se_CS))`

`### Store the values of the 100,000 iterations in a table`

`results_CS_bayes_modified<-as.matrix(consumer_staple_Bayes_Garch_modified$chain1)`

`### Look at potential burn in period`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_modified[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_CS_bayes_modified[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_CS_bayes_modified[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`### Remove first 20,000 iterations`
`results_CS_bayes_modified_final<-results_CS_bayes_modified[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_modified_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_modified_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_modified_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_CS_modified_A0<-quantile(results_CS_bayes_modified_final[,1],c(0.025,0.975))`
`mean(results_CS_bayes_modified_final[,1])`

`#### CI= (0.0669, 0.2909)`
`### mean= 0.183459`



`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_modified_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_modified_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_modified_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_CS_modified_A1<-quantile(results_CS_bayes_modified_final[,2],c(0.025,0.975))`
`mean(results_CS_bayes_modified_final[,2])`

`#### CI=(0.00793,0.17842)`
`### mean= 0.07515959`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_CS_bayes_modified_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_CS_bayes_modified_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_CS_bayes_modified_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_CS_modified_B<-quantile(results_CS_bayes_modified_final[,3],c(0.025,0.975))`
`mean(results_CS_bayes_modified_final[,3])`

`#### CI= (0.0179,0.7233)`
`### mean= 0.3290481`



`########## EXAMINATION OF FINANCIAL SECTOR`

`### Download the adjusted close values for Vanguard Financial ETF `
`### from January 1, 2005 to January 1, 2007. `

`financial_quote_price<-get.hist.quote(instrument = "VFH", start= "2005-01-01", end = "2007-01-01", quote = "AdjClose")`

`### Convert these values into a vector`

`financial_quote_price<-as.vector(financial_quote_price)`

`### Convert the adjusted close values for this ETF into percent log return values in order`
`### to perform subsequent analyses. Note that the first value will be NA which`
`### will be removed.`

`financial_logR<- diff(log(financial_quote_price), lag=1)`

`### Convert this into a vector in order to use with bayesGARCH function`
`financial_logR<-as.vector(financial_logR)`
`financial_logR<-financial_logR[!is.na(financial_logR)]`
`financial_logR<-100*financial_logR`


`### Perform an analysis using QMLE`

`financial_MLE_Garch<-garchFit(data= financial_logR, cond.dist="QMLE")`

`summary(financial_MLE_Garch)`
`### extract MLE estimates and standard errors`

`a_0_financial<-0.017058`
`a_0se_financial<-0.007662`
`a_1_financial<-0.037866`
`a_1se_financial<-0.014487`
`b_1_financial<-0.927563`
`b_1se_financial<-0.013657`

`### Perform the MCMC analysis of the posterior with 100,000 iterations`

`financial_Bayes_Garch<-bayesGARCH(financial_logR, control=list(l.chain=100000))`

`### Store the values of the 100,000 iterations in a table`

`results_financial_bayes<-as.table(financial_Bayes_Garch$chain1)`


`### Look at burn in period`
`par(mfrow=c(1,3))`
`plot(results_financial_bayes[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_financial_bayes[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_financial_bayes[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_financial_Bayes_final<-results_financial_bayes[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_financial_Bayes_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_Bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_Bayes_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_financial_A0<-quantile(results_financial_Bayes_final[,1],c(0.025,0.975))`
`mean(results_financial_Bayes_final[,1])`

`#### CI= (0.0818, 0.5313)`
`### mean=0.3204663`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_financial_Bayes_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_Bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_Bayes_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_financial_A1<-quantile(results_financial_Bayes_final[,2],c(0.025,0.975))`
`mean(results_financial_Bayes_final[,2])`

`#### CI=(0.000884,0.098362)`
`### mean= 0.03005198`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_financial_Bayes_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_Bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_Bayes_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_financial_B<-quantile(results_financial_Bayes_final[,3],c(0.025,0.975))`
`mean(results_financial_Bayes_final[,3])`

`#### CI= (0.0155,0.7994)`
`### mean=0.3541942`


`#### Save the QMLE estimates and standard errors for alpha0, alpha1, beta `
`### in order to use them to specify the priors for alpha0, alpha1, beta `

`alpha_values_financial<-c(a_0_financial,a_1_financial)`
`alpha_se_financial<-c(a_0se_financial,a_1se_financial)`
`beta_values_financial<-b_1_financial`
`beta_se_financial<-b_1se_financial`


`### Perform the MCMC analysis of the posterior with 100,000 iterations with`
`### the additional constraints on the priors described above`

`financial_Bayes_Garch_modified<-bayesGARCH(financial_logR, control= list(`
  `l.chain=100000, mu.alpha=alpha_values_financial,Sigma.alpha= alpha_se_financial,`
  `mu.beta=beta_values_financial, Sigma.beta= beta_se_financial))`

`### Store the values of the 100,000 iterations in a table`

`results_financial_bayes_modified<-as.table(financial_Bayes_Garch_modified$chain1)`


`### Look at potential burn in period`
`par(mfrow=c(1,3))`
`plot(results_financial_bayes_modified[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_financial_bayes_modified[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_financial_bayes_modified[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_financial_bayes_modified_final<-results_financial_bayes_modified[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_financial_bayes_modified_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_bayes_modified_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_bayes_modified_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_financial_modified_A0<-quantile(results_financial_bayes_modified_final[,1],c(0.025,0.975))`
`mean(results_financial_bayes_modified_final[,1])`

`#### CI= (0.0902, 0.5354)`
`### mean=0.319545`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_financial_bayes_modified_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_bayes_modified_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_bayes_modified_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_financial_modified_A1<-quantile(results_financial_bayes_modified_final[,2],c(0.025,0.975))`
`mean(results_financial_bayes_modified_final[,2])`

`#### CI= (0.0000869,0.103148)`
`### mean= 0.03050056`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_financial_bayes_modified_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_financial_bayes_modified_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_financial_bayes_modified_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_financial_modified_B<-quantile(results_financial_bayes_modified_final[,3],c(0.025,0.975))`
`mean(results_financial_bayes_modified_final[,3])`

`#### CI= (0.0124,0.7836)`
`### mean=0.3571347`



`########## EXAMINATION OF ENERGY SECTOR`

`### Download the adjusted close values for Vanguard Energy ETF `
`### from January 1, 2005 to January 1, 2007. `

`energy_quote_price<-get.hist.quote(instrument = "VDE", start= "2005-01-01", end = "2007-01-01", quote = "AdjClose")`

`### Convert these values into a vector`

`energy_quote_price<-as.vector(energy_quote_price)`

`### Convert the adjusted close values for this ETF into percent log return values in order`
`### to perform subsequent analyses. Note that the first value will be NA which`
`### will be removed.`

`energy_logR<- diff(log(energy_quote_price), lag=1)`

`### Convert this into a vector in order to use with bayesGARCH function`
`energy_logR<-as.vector(energy_logR)`
`energy_logR<-energy_logR[!is.na(energy_logR)]`
`energy_logR<-100*energy_logR`

`### Perform an analysis using QMLE`
`energy_MLE_Garch<-garchFit(data= energy_logR, cond.dist="QMLE")`

`### extract estimates and standard errors of a0, a1, b1`
`summary(energy_MLE_Garch)`


`a_0_energy<-0.18491`
`a_0se_energy<-0.07409`
`a_1_energy<-0.06778`
`a_1se_energy<-0.02152`
`b_1_energy<-0.85555`
`b_1se_energy<-0.03839`

`### Perform the MCMC analysis of the posterior with 100,000 iterations`

`energy_Bayes_Garch<-bayesGARCH(energy_logR, control=list(l.chain=100000))`

`### Store the values of the 100,000 iterations in a table`
`results_energy_Bayes<-as.table(energy_Bayes_Garch$chain1)`

`### Look at burn in period... Still need to do this`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_energy_Bayes[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_energy_Bayes[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`


`#### Remove the first 20,000 estimates`

`results_energy_Bayes_final<-results_energy_Bayes[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_energy_A0<-quantile(results_energy_Bayes_final[,1],c(0.025,0.975))`
`mean(results_energy_Bayes_final[,1])`

`#### CI= (0.135, 1.483)`
`### mean=0.438953`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_energy_A1<-quantile(results_energy_Bayes_final[,2],c(0.025,0.975))`
`mean(results_energy_Bayes_final[,2])`

`#### CI=(0.0222,0.16)`
`### mean= 0.07796409`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_energy_B<-quantile(results_energy_Bayes_final[,3],c(0.025,0.975))`
`mean(results_energy_Bayes_final[,3])`

`#### CI= (0.304,0.9)`
`### mean=0.7456725`


`#### Save the QMLE estimates and standard errors for alpha0, alpha1, beta `
`### in order to use them to specify the priors for alpha0, alpha1, beta `
`alpha_values_energy<-c(a_0_energy,a_1_energy)`
`alpha_se_energy<-c(a_0se_energy,a_1se_energy)`
`beta_values_energy<-b_1_energy`
`beta_se_energy<-b_1se_energy`

`### Perform the MCMC analysis of the posterior with 100,000 iterations with`
`### the additional constraints on the priors described above`

`energy_Bayes_Garch_modified<-bayesGARCH(energy_logR, control= list(`
  `l.chain=100000, mu.alpha=alpha_values_energy,Sigma.alpha= alpha_se_energy,`
  `mu.beta=beta_values_energy, Sigma.beta= beta_se_energy))`

`### Store the values of the 100,000 iterations in a table`

`results_energy_Bayes_modified<-as.table(energy_Bayes_Garch_modified$chain1)`


`### Look at potential burn in period`

`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_modified[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_energy_Bayes_modified[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_energy_Bayes_modified[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_energy_Bayes_modified_final<-results_energy_Bayes_modified[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_modified_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_modified_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_modified_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_energy_modified_A0<-quantile(results_energy_Bayes_modified_final[,1],c(0.025,0.975))`
`mean(results_energy_Bayes_modified_final[,1])`

`#### CI= (0.143, 1.597)`
`### mean=0.4977407`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_modified_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_modified_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_modified_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_energy_modified_A1<-quantile(results_energy_Bayes_modified_final[,2],c(0.025,0.975))`
`mean(results_energy_Bayes_modified_final[,2])`

`#### CI=(0.0231,0.169)`
`### mean= 0.08171782`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_energy_Bayes_modified_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_energy_Bayes_modified_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_energy_Bayes_modified_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_energy_modified_B<-quantile(results_energy_Bayes_modified_final[,3],c(0.025,0.975))`
`mean(results_energy_Bayes_modified_final[,3])`

`#### CI= (0.263,0.894)`
`### mean=0.7180639`

`########## EXAMINATION OF TECHNOLOGY SECTOR`
`### Download the adjusted close values for Vanguard Information Technology ETF `
`### from January 1, 2005 to January 1, 2007.`

`Tech_quote_price<-get.hist.quote(instrument = "VGT", start= "2005-01-01", end = "2007-01-01", quote = "AdjClose")`

`### Convert these values into a vector`

`Tech_quote_price<-as.vector(Tech_quote_price)`

`### Convert the adjusted close values for this ETF into percent log return values in order`
`### to perform subsequent analyses. Note that the first value will be NA which`
`### will be removed.`

`Tech_logR<- diff(log(Tech_quote_price), lag=1)`

`### Convert this into a vector in order to use with bayesGARCH function`
`Tech_logR<-as.vector(Tech_logR)`
`Tech_logR<-Tech_logR[!is.na(Tech_logR)]`
`Tech_logR<-100*Tech_logR`

`### Perform an analysis using QMLE`

`Tech_MLE_Garch<-garchFit(data= Tech_logR, cond.dist="QMLE")`

`summary(Tech_MLE_Garch)`
`### extract MLE estimates and standard errors`

`a_0_Tech<-0.02428`
`a_0se_Tech<-0.01552`
`a_1_Tech<-0.03152`
`a_1se_Tech<-0.01404`
`b_1_Tech<-0.93774`
`b_1se_Tech<-0.02481`


`### Perform the MCMC analysis of the posterior with 100,000 iterations`

`Tech_Bayes_Garch<-bayesGARCH(Tech_logR, control=list(l.chain=100000))`

`### Store the values of the 100,000 iterations in a table`

`results_Tech_Bayes<-as.table(Tech_Bayes_Garch$chain1)`

`### Look at potential burn in period`
`par(mfrow=c(1,3))`
`plot(results_Tech_Bayes[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_Tech_Bayes[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_Tech_Bayes[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_Tech_bayes_final<-results_Tech_Bayes[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_Tech_bayes_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_bayes_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_Tech_A0<-quantile(results_Tech_bayes_final[,1],c(0.025,0.975))`
`mean(results_Tech_bayes_final[,1])`

`#### CI= (0.308, 0.827)`
`### mean=0.6065561`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_Tech_bayes_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_bayes_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_Tech_A1<-quantile(results_Tech_bayes_final[,2],c(0.025,0.975))`
`mean(results_Tech_bayes_final[,2])`

`#### CI= (0.00292,0.17782)`
`### mean= 0.06288709`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_Tech_bayes_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_bayes_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_Tech_B<-quantile(results_Tech_bayes_final[,3],c(0.025,0.975))`
`mean(results_Tech_bayes_final[,3])`

`#### CI= (0.007325573,0.563349184) `
`### mean=0.2008881`


`#### Save the QMLE estimates and standard errors for alpha0, alpha1, beta `
`### in order to use them to specify the priors for alpha0, alpha1, beta`

`alpha_values_Tech<-c(a_0_Tech,a_1_Tech)`
`alpha_se_Tech<-c(a_0se_Tech,a_1se_Tech)`
`beta_values_Tech<-b_1_Tech`
`beta_se_Tech<-b_1se_Tech`

`### Perform the MCMC analysis of the posterior with 100,000 iterations with`
`### the additional constraints on the priors described above`

`Tech_Bayes_Garch_modified<-bayesGARCH(Tech_logR, control= list(`
  `l.chain=100000, mu.alpha=alpha_values_Tech,Sigma.alpha= alpha_se_Tech,`
  `mu.beta=beta_values_Tech, Sigma.beta= beta_se_Tech))`

`### Store the values of the 100,000 iterations in a table`

`results_Tech_Bayes_modified<-as.table(Tech_Bayes_Garch_modified$chain1)`

`### Look at potential burn in period`
`par(mfrow=c(1,3))`
`plot(results_Tech_Bayes_modified[,1], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[0]))`
`plot(results_Tech_Bayes_modified[,2], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(alpha[1]))`
`plot(results_Tech_Bayes_modified[,3], type= "l" ,xlab= "Iteration", ylab= "value", main= expression(beta))`

`#### Remove the first 20,000 estimates`

`results_Tech_Bayes_modified_final<-results_Tech_Bayes_modified[20001:100000,]`

`#### Diagnostic for alpha0`
`par(mfrow=c(1,3))`
`plot(results_Tech_Bayes_modified_final[,1],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_Bayes_modified_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_Bayes_modified_final[,1],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[0]), outer=TRUE, side=3, padj=3)`
`CI_Tech_modified_A0<-quantile(results_Tech_Bayes_modified_final[,1],c(0.025,0.975))`
`mean(results_Tech_Bayes_modified_final[,1])`

`#### CI= (0.3148967 0.8254656)`
`### mean=0.6064766`

`### Diagnostics for alpha1`
`par(mfrow=c(1,3))`
`plot(results_Tech_Bayes_modified_final[,2],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_Bayes_modified_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_Bayes_modified_final[,2],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(alpha[1]), outer=TRUE, side=3, padj=3)`
`CI_Tech_modified_A1<-quantile(results_Tech_Bayes_modified_final[,2],c(0.025,0.975))`
`mean(results_Tech_Bayes_modified_final[,2])`

`#### CI=(0.002801643, 0.171374557) `
`### mean= 0.0623697`

`#### Diagnostic for beta1`
`par(mfrow=c(1,3))`
`plot(results_Tech_Bayes_modified_final[,3],type='l',col='blue', xlab= "Index", ylab= "value")`
`hist(results_Tech_Bayes_modified_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = "")`
`acf(results_Tech_Bayes_modified_final[,3],lag=50,col='red', ylab="acf", main="")`
`mtext(expression(beta), outer=TRUE, side=3, padj=3)`
`CI_Tech_modified_B<-quantile(results_Tech_Bayes_modified_final[,3],c(0.025,0.975))`
`mean(results_Tech_Bayes_modified_final[,3])`

`#### CI= 0.006966125 0.554292796 `
`### mean=0.2010796`

`########## VISUALIZATION OF FREQUENTIST VS BAYESIAN`

`#### Plot code for consumer staples`
`par(mfrow=c(1,3),oma = c(0, 0, 2, 0))`
`hist(results_CS_bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[0]), xlim = c(0.0,0.4))`
`abline(v=a_0_CS, col="red")`
`hist(results_CS_bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[1]))`
`abline(v=a_1_CS, col="red")`
`hist(results_CS_bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = expression(beta), xlim=c(0,1))`
`abline(v=b_1_CS, col="red")`
`mtext("Consumer Staples", outer=TRUE, cex=1.5)`


`#### Plot for energy`
`par(mfrow=c(1,3),oma = c(0, 0, 2, 0))`
`hist(results_energy_Bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[0]))`
`abline(v=a_0_CS, col="red")`
`hist(results_energy_Bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[1]))`
`abline(v=a_1_CS, col="red")`
`hist(results_energy_Bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = expression(beta), xlim=c(0,1))`
`abline(v=b_1_CS, col="red")`
`mtext("Energy", outer=TRUE, cex=1.5)`

`### Plot for financial`
`par(mfrow=c(1,3),oma = c(0, 0, 2, 0))`
`hist(results_financial_Bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[0]))`
`abline(v=a_0_CS, col="red")`
`hist(results_financial_Bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[1]))`
`abline(v=a_1_CS, col="red")`
`hist(results_financial_Bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = expression(beta), xlim=c(0,1))`
`abline(v=b_1_CS, col="red")`
`mtext("Financial", outer=TRUE, cex=1.5)`

`### Plot for financial`
`par(mfrow=c(1,3),oma = c(0, 0, 2, 0))`
`hist(results_financial_Bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[0]))`
`abline(v=a_0_CS, col="red")`
`hist(results_financial_Bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[1]))`
`abline(v=a_1_CS, col="red")`
`hist(results_financial_Bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = expression(beta), xlim=c(0,1))`
`abline(v=b_1_CS, col="red")`
`mtext("Financial", outer=TRUE, cex=1.5)`

`### Plot for Tech`
`par(mfrow=c(1,3),oma = c(0, 0, 2, 0))`
`hist(results_Tech_bayes_final[,1],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[0]))`
`abline(v=a_0_CS, col="red")`
`hist(results_Tech_bayes_final[,2],breaks=50,prob=T,col='blue', xlab="value", main = expression(alpha[1]))`
`abline(v=a_1_CS, col="red")`
`hist(results_Tech_bayes_final[,3],breaks=50,prob=T,col='blue', xlab="value", main = expression(beta), xlim=c(0,1))`
`abline(v=b_1_CS, col="red")`
`mtext("Information Technology", outer=TRUE, cex=1.5)`


`########## VISUALIZATION OF BAYESIAN VS BAYESIAN WITH INFORMATIVE PRIOR`

`### Compare Bayesian fits for consumer staples`

`#### alpha0`

`alpha_0_cs<-data.frame(results=results_CS_bayes_final[,1])`
`alpha_0_cs_modified<-data.frame(results=results_CS_bayes_modified_final[,1])`

`### Add column with prior type`
`alpha_0_cs$prior<-'noninformative'`
`alpha_0_cs_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_0_cs_compare<-rbind(alpha_0_cs, alpha_0_cs_modified)`


`#### alpha1`

`alpha_1_cs<-data.frame(results=results_CS_bayes_final[,2])`
`alpha_1_cs_modified<-data.frame(results=results_CS_bayes_modified_final[,2])`

`### Add column with prior type`
`alpha_1_cs$prior<-'noninformative'`
`alpha_1_cs_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_1_cs_compare<-rbind(alpha_1_cs, alpha_1_cs_modified)`

`#### beta1`

`beta_1_cs<-data.frame(results=results_CS_bayes_final[,3])`
`beta_1_cs_modified<-data.frame(results=results_CS_bayes_modified_final[,3])`

`### Add column with prior type`
`beta_1_cs$prior<-'noninformative'`
`beta_1_cs_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`beta_1_cs_compare<-rbind(beta_1_cs, beta_1_cs_modified)`

`#### Use ggplot to put histograms together `
`a_0_cs_hist<-ggplot(alpha_0_cs_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                     `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[0]))`
`### Use ggplot to put histograms together`
`a_1_cs_hist<-ggplot(alpha_1_cs_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                     `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[1]))`
`### Use ggplot to put histograms together`
`b_1_cs_hist<-ggplot(beta_1_cs_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                    `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(beta))`
`### Use multiplot to put all three charts in one image`
`multiplot(a_0_cs_hist,a_1_cs_hist,b_1_cs_hist)`






`##### Energy Sector`

`#### alpha0`

`alpha_0_energy<-data.frame(results=results_energy_Bayes_final[,1])`
`alpha_0_energy_modified<-data.frame(results=results_energy_Bayes_modified_final[,1])`

`### Add column with prior type`
`alpha_0_energy$prior<-'noninformative'`
`alpha_0_energy_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_0_energy_compare<-rbind(alpha_0_energy, alpha_0_energy_modified)`


`#### alpha1`

`alpha_1_energy<-data.frame(results=results_energy_Bayes_final[,2])`
`alpha_1_energy_modified<-data.frame(results=results_energy_Bayes_modified_final[,2])`

`### Add column with prior type`
`alpha_1_energy$prior<-'noninformative'`
`alpha_1_energy_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_1_energy_compare<-rbind(alpha_1_energy, alpha_1_energy_modified)`


`#### beta1`

`beta_1_energy<-data.frame(results=results_energy_Bayes_final[,3])`
`beta_1_energy_modified<-data.frame(results=results_energy_Bayes_modified_final[,3])`

`### A column with prior type`
`beta_1_energy$prior<-'noninformative'`
`beta_1_energy_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`beta_1_energy_compare<-rbind(beta_1_energy, beta_1_energy_modified)`

`#### Use ggplot to put histograms together `
`a_0_energy_hist<-ggplot(alpha_0_energy_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                             `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[0]))`
`### Use ggplot to put histograms together`
`a_1_energy_hist<-ggplot(alpha_1_energy_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                             `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[1]))`
`### Use ggplot to put histograms together`
`b_1_energy_hist<-ggplot(beta_1_energy_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                            `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(beta))`
`multiplot(a_0_energy_hist,a_1_energy_hist,b_1_energy_hist)`


`##### Financial Sector`

`#### alpha0`

`alpha_0_financial<-data.frame(results=results_financial_Bayes_final[,1])`
`alpha_0_financial_modified<-data.frame(results=results_financial_bayes_modified_final[,1])`

`### Add column with prior type`
`alpha_0_financial$prior<-'noninformative'`
`alpha_0_financial_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_0_financial_compare<-rbind(alpha_0_financial, alpha_0_financial_modified)`


`#### alpha1`

`alpha_1_financial<-data.frame(results=results_financial_Bayes_final[,2])`
`alpha_1_financial_modified<-data.frame(results=results_financial_bayes_modified_final[,2])`

`### Add column with prior type`
`alpha_1_financial$prior<-'noninformative'`
`alpha_1_financial_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_1_financial_compare<-rbind(alpha_1_financial, alpha_1_financial_modified)`


`#### beta1`

`beta_1_financial<-data.frame(results=results_financial_Bayes_final[,3])`
`beta_1_financial_modified<-data.frame(results=results_financial_bayes_modified_final[,3])`

`### A column with prior type`
`beta_1_financial$prior<-'noninformative'`
`beta_1_financial_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`beta_1_financial_compare<-rbind(beta_1_financial, beta_1_financial_modified)`

`#### Use ggplot to put histograms together `
`a_0_financial_hist<-ggplot(alpha_0_financial_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                                   `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[0]))`
`### Use ggplot to put histograms together`
`a_1_financial_hist<-ggplot(alpha_1_financial_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                                   `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[1]))`
`### Use ggplot to put histograms together`
`b_1_financial_hist<-ggplot(beta_1_financial_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                                  `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(beta))`
`multiplot(a_0_financial_hist,a_1_financial_hist,b_1_financial_hist)`





`##### Tech Sector`

`#### alpha0`

`alpha_0_Tech<-data.frame(results=results_Tech_bayes_final[,1])`
`alpha_0_Tech_modified<-data.frame(results=results_Tech_Bayes_modified_final[,1])`

`### Add column with prior type`
`alpha_0_Tech$prior<-'noninformative'`
`alpha_0_Tech_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_0_Tech_compare<-rbind(alpha_0_Tech, alpha_0_Tech_modified)`


`#### alpha1`

`alpha_1_Tech<-data.frame(results=results_Tech_bayes_final[,2])`
`alpha_1_Tech_modified<-data.frame(results=results_Tech_Bayes_modified_final[,2])`

`### Add column with prior type`
`alpha_1_Tech$prior<-'noninformative'`
`alpha_1_Tech_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`alpha_1_Tech_compare<-rbind(alpha_1_Tech, alpha_1_Tech_modified)`


`#### beta1`

`beta_1_Tech<-data.frame(results=results_Tech_bayes_final[,3])`
`beta_1_Tech_modified<-data.frame(results=results_Tech_Bayes_modified_final[,3])`

`### A column with prior type`
`beta_1_Tech$prior<-'noninformative'`
`beta_1_Tech_modified$prior<-'informative'`

`### Combine the two dataframes into one`
`beta_1_Tech_compare<-rbind(beta_1_Tech, beta_1_Tech_modified)`

`#### Use ggplot to put histograms together `
`a_0_Tech_hist<-ggplot(alpha_0_Tech_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                         `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[0]))`
`### Use ggplot to put histograms together`
`a_1_Tech_hist<-ggplot(alpha_1_Tech_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                         `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(alpha[1]))`
`### Use ggplot to put histograms together`
`b_1_Tech_hist<-ggplot(beta_1_Tech_compare, aes(results, fill = prior)) + geom_histogram(alpha = .3, `
                                                                                        `aes(y = ..density..), position = 'identity', binwidth = .01)+ ggtitle(expression(beta))`
`multiplot(a_0_Tech_hist,a_1_Tech_hist,b_1_Tech_hist)`
