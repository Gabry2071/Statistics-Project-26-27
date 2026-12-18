#### GLM MODELS (BINARY LOGISTIC REGRESSION) ####
#First test: screening
#CONTROL VS (BENIGN + MALIGNANT)

Suspected_PDAC <- dataset[dataset$diagnosis %in% c(2, 3), ]

#  dummy vector (1 for diagnosis 2 or 3, 0 otherwise)
y_bin <- as.integer(dataset$diagnosis %in% c(2, 3))

# Verifica subito quanti 1 e quanti 0 hai ottenuto
table(y_bin, useNA = "ifany")

# Stima il modello logistico binario
screening_model <- glm(
  y_bin ~ LYVE1_Norm + REG1B_Norm + TFF1_Norm + sex + age,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(screening_model)

#non significativi: REG1B_Norm e age
# rimuovo reg1b_norm (che ha ul p value maggiore)

screening_model2 <- glm(
  y_bin ~ LYVE1_Norm + TFF1_Norm + sex + age,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(screening_model2)

#age is still not significant, I will remove it

screening_model3 <- glm(
  y_bin ~ LYVE1_Norm + TFF1_Norm + sex,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(screening_model3)
#LYVE1 NORM IS LEADING

#LET'S PERFORM ANOVA TEST
anova(screening_model, screening_model3)
#Poiché p = 0.4124 (CHI SQUARE)
#non c'è una differenza statisticamente significativa tra il modello completo e quello più semplice

#rimuovere REG1B_Norm e age non fa perdere potere esplicativo in modo significativo. A parità di prestazioni sul test di devianza, il Model 2 è preferibile per parsimonia

#Second model
y_bin_2 <- ifelse(dataset$diagnosis == 2, 0,
                  ifelse(dataset$diagnosis == 3, 1, NA))

# Controlla il risultato (inclusi eventuali NA)
table(y_bin_2, useNA = "ifany") #qua gli NAs saranno quelli del gruppo 1

clinical_model <- glm(
  y_bin_2 ~ LYVE1_Norm + REG1B_Norm + TFF1_Norm + sex + age,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(clinical_model)
#age, lyve1norm are veery much significant
#tff1 norm and sex are not
#remove sex as it has the highest pvalue

clinical_model2 <- glm(
  y_bin_2 ~ LYVE1_Norm + REG1B_Norm + TFF1_Norm + age,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(clinical_model2)
#tff1 norm still not significant

clinical_model3 <- glm(
  y_bin_2 ~ LYVE1_Norm + REG1B_Norm + age,
  family = binomial(link = "logit"),
  data   = dataset
)

summary(clinical_model3)
#now reg1bnorm has become even more significant

anova(clinical_model, clinical_model3)
