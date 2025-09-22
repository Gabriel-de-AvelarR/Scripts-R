library(FrF2) 

#importa os dados a serem analisados 
dados <- read.table("EVANS.dat", skip=25, header = FALSE)
colnames(dados) <- c("Y1", "Y2", "Y3", "X1", "X2", "X3")

#define o planejamento experimental
plan = FrF2(nruns = 8,
                   nfactors =  3,
                   replications = 1,
                   repeat.only = FALSE,
                   factor.names = list(
                     Structural = c(-1, 1),
                     Detection = c(-1, 1),
                     Suppression = c(-1, 1)),
                   randomize = FALSE)

#adiciona respostas
plan_Y1 <- add.response(plan, response=dados$Y1)
plan_Y2 <- add.response(plan, response=dados$Y2)
plan_Y3 <- add.response(plan, response=dados$Y3)

#graficos para Y1
MEPlot(plan_Y1, main="MEPlot - Y1 ($ Loss)")
IAPlot(plan_Y1, main="IAPlot = Y1 ($Loss)")
DanielPlot(plan_Y1, code=TRUE, half=TRUE, alpha=0.1, main="DanielPlot - Y1 ($Loss)")

#graficos para Y2
MEPlot(plan_Y2, main="MEPlot - Y2 (LRF - Commercial)")
IAPlot(plan_Y2, main="IAPlot = Y2 (LRF - Commercial)")
DanielPlot(plan_Y2, code=TRUE, half=TRUE, alpha=0.1, main="DanielPlot - Y2 (LRF - Commercial)")

#graficos para Y3
MEPlot(plan_Y3, main="MEPlot - Y3 (LRF - Institutional)")
IAPlot(plan_Y3, main="IAPlot = Y3 (LRF - Institutional)")
DanielPlot(plan_Y3, code=TRUE, half=TRUE, alpha=0.1, main="DanielPlot - Y3 (LRF - Institutional)")

#modelos lineares
plan.modelY1 = lm(dados.Y1 ~ Structural*Detection*Suppression, data = plan_Y1)
plan.modelY2 = lm(dados.Y2 ~ Structural*Detection*Suppression, data = plan_Y2)
plan.modelY3 = lm(dados.Y3 ~ Structural*Detection*Suppression, data = plan_Y3)

#ANOVA (análise de variancia)
plan.anovaY1 = anova(plan.modelY1)
plan.anovaY2 = anova(plan.modelY2)
plan.anovaY3 = anova(plan.modelY3)

#----------------------------------
#funcao para calculo das influencias
#----------------------------------

calc_influence <- function(anova_table){
  #Extrai os vetores de soma de quadrados, graus de liberdade e quadrados medios
  SS <- anova_table[["Sum Sq"]]
  df <- anova_table[["Df"]]
  MS <- anova_table[["Mean Sq"]]
  
  SSTotal <- sum(SS)
  
  #como o dataset é 2k fatorial, nao ha estudo de variancia, erro ou residuos
  pct_total <- SS / SSTotal * 100
  
  data.frame(
    Effect = rownames(anova_table),
    Percent_of_Total = round(pct_total, 3)
  )
}

influenciaY1 <- calc_influence(plan.anovaY1)
influenciaY2 <- calc_influence(plan.anovaY2)
influenciaY3 <- calc_influence(plan.anovaY3)

print(influenciaY1)
print(influenciaY2)
print(influenciaY3)
