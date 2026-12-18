options(scipen = 999)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggsignif)

#### LOADING THE DATASET, AND PREPARING IT ####
dataset = read.csv("Debernardi et al 2020 data.csv", header=TRUE, row.names=1, check.names = FALSE)

dataset <- dataset[-which(abs(dataset$TFF1 / (1000 * dataset$LYVE1) - 1) < 1e-5), ]
#questo per eliminare la diagonale del plot (prima presentazione progetto)


dataset$LYVE1 <- as.numeric(dataset$LYVE1)
dataset$creatinine <- as.numeric(dataset$creatinine)
dataset$REG1B <- as.numeric(dataset$REG1B)
dataset$TFF1 <- as.numeric(dataset$TFF1)

dataset$diagnosis <- factor(dataset$diagnosis, levels = c("1", "2", "3"))#ordered = TRUE)
dataset$sex <- factor(dataset$sex)

##Creating columns for normalized values (and log transformed)
dataset$LYVE1_Norm <- log(dataset$LYVE1 / dataset$creatinine)
dataset$REG1B_Norm <- log(dataset$REG1B / dataset$creatinine)
dataset$TFF1_Norm <- log(dataset$TFF1 / dataset$creatinine)


#### PRESENTAZIONE DEL DATASET ####
#install.packages('plotly')
library(plotly)


##PERCENTAGE OF SAMPLES PER GROUP #ok!!!!!!
plot_torta <- function(
    df,
    colonna_gruppo,
    testi_legenda = NULL,
    titolo = "Percentage of samples per group",
    dimensione_gruppo = 18,
    dimensione_dettaglio = 14,
    posizione_testo = "inside" # "inside", "outside" o "auto"
) {
  df_pct <- df |>
    count({{ colonna_gruppo }}, name = "n") |>
    mutate(
      nome_gruppo = as.character({{ colonna_gruppo }}),
      voce_legenda = if (is.null(testi_legenda)) {
        nome_gruppo
      } else {
        testi_legenda
      }
    )
  
  template_fetta <- paste0(
    "<span style='font-size:", dimensione_gruppo, "px;'><b>%{customdata}</b></span><br>",
    "<span style='font-size:", dimensione_dettaglio, "px;'><b>%{percent}</b></span><br>",
    "<span style='font-size:", dimensione_dettaglio, "px;'>n=%{value}</span>"
  )
  
  titolo_formattato <- paste0("<i><b>", titolo, "</b></i>")
  
  plot_ly(
    df_pct,
    labels = ~voce_legenda,
    values = ~n,
    customdata = ~nome_gruppo,
    type = "pie",
    sort = FALSE,
    textinfo = "none",
    texttemplate = template_fetta,
    textposition = posizione_testo,
    hoverinfo = "none",
    marker = list(
      colors = c("#50C878", "#B284BE", "#FE0000"),
      line = list(color = "#FFFFFF", width = 1.5)
    )
  ) |>
    layout(
      title = list(
        text = titolo_formattato,
        x = 0.5,
        y = 0.90,      # abbassa il titolo rispetto al bordo superiore (default ~0.96)
        yanchor = "top"
      ),
      margin = list(t = 90),
      showlegend = TRUE
    )
}

plot_torta(dataset, diagnosis)

# Percentuale maschi/femmine divisa per diagnosi #CHECKED  ---> OK!!!!!!!

tot_men <- dataset %>% 
  filter(sex == "M") %>% nrow()

tot_women <- dataset %>% 
  filter(sex == "F") %>% nrow()

sex_diag <- dataset %>%
  group_by(diagnosis, sex) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(diagnosis) %>%
  mutate(perc = n / sum(n) * 100)

ggplot(sex_diag, aes(x = diagnosis, y = perc, fill = sex)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", perc)),
            position = position_stack(vjust = 0.5), size = 4.5, color = "white", fontface = "bold") +
  annotate("text", 
           x = 2, y = 105,
           label = sprintf("Total: %d Women, %d Men", tot_women, tot_men),
           size = 4, color = "gray30", fontface = "italic")+
  
  scale_fill_manual(values = c("F" = "#e07a5f", "M" = "#2b5c8f"),
                    labels = c("F" = "Women" , "M" ="Men"),
                    name = NULL) +
  scale_x_discrete(labels = c("1" = "Control",
                              "2" = "Benign",
                              "3" = "PDAC")) +
  labs(title = "Sex distribution by diagnosis", 
       subtitle = "Percentage of male and female patients within each diagnostic group",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"),
        panel.grid.major.x = element_blank(),
        strip.text = element_text(face = "bold", size = 10),
        axis.text.y = element_blank(), 
        axis.text.x = element_text( hjust = 0.5, face = "bold")) 

## Età divisa per diagnosi #OK!!!!!!!

# 1. Calcoliamo la media dell'età per ciascun gruppo
medie_gruppi <- dataset %>%
  group_by(diagnosis) %>%
  summarise(media = mean(age, na.rm = TRUE))

# 2. Creazione del grafico con linee e etichette della media
ggplot(dataset, aes(x = age, fill = diagnosis)) +
  geom_histogram(binwidth = 5, color = "white", alpha = 0.9) +
  
  # Linea verticale tratteggiata per la media
  geom_vline(
    data = medie_gruppi,
    aes(xintercept = media),
    color = "black", linetype = "dashed", linewidth = 0.8
  ) +
  
  # Testo con il valore della media in ogni singolo facet
  geom_text(
    data = medie_gruppi,
    aes(x = media, y = Inf, label = sprintf("Mean: %.1f", media)),
    vjust = 1.5,   # Distanza dal bordo superiore del grafico
    hjust = -0.1,  # Leggermente spostato a destra rispetto alla linea verticale
    size = 3.5, color = "black", fontface = "bold", inherit.aes = FALSE
  ) +
  
  facet_wrap(~ diagnosis) +
  scale_fill_manual(values = c("#50C878", "#B284BE", "#FE0000")) +
  labs(title = "Age Distribution by Diagnosis", 
       subtitle = "Dashed vertical lines and values indicate mean age per group",
       x = "Age (years)", 
       y = "Number of Samples") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"),
        strip.text = element_text(face = "bold", size = 11),
        panel.grid.minor = element_blank())

#### EXPLORATIVE ANALYSIS ####

####LYVE1 ####
# Description an analysis of: LYVE1

LYVE1_1 = dataset$LYVE1_Norm[dataset$diagnosis == 1]
LYVE1_2 = dataset$LYVE1_Norm[dataset$diagnosis == 2]
LYVE1_3 = dataset$LYVE1_Norm[dataset$diagnosis == 3]

summary(LYVE1_1)
summary(LYVE1_2)
summary(LYVE1_3)

# MEAN 
LYVE1_m1 = mean(LYVE1_1) 
LYVE1_m2 = mean(LYVE1_2) 
LYVE1_m3 = mean(LYVE1_3) 

#MEDIAN 
LYVE1_med1 = median(LYVE1_1) 
LYVE1_med2 = median(LYVE1_2) 
LYVE1_med3 = median(LYVE1_3) 

#QUANTILES 
LYVE1_q1 = quantile(LYVE1_1) # quantiles diagnosis 1
LYVE1_q1
LYVE1_q2 = quantile(LYVE1_2) # quantiles diagnosis 2
LYVE1_q2
LYVE1_q3 = quantile(LYVE1_3) # quantiles diagnosis 3
LYVE1_q3

#VARIANCE 
LYVE1_var1 = var(LYVE1_1) # 4.227097
LYVE1_var2 = var(LYVE1_2) # 32.36012
LYVE1_var3 = var(LYVE1_3) # 78.44902

#STANDARD DEVIATION 
LYVE1_sd1 = sd(LYVE1_1) # 2.05599 sd diagnosis 1
LYVE1_sd2 = sd(LYVE1_2) # 5.688595 sd diagnosis 2
LYVE1_sd3 = sd(LYVE1_3) # 8.857145 sd diagnosis 3

#INTERQUANTILE RANGE 
LYVE1_iqr1 = IQR(LYVE1_1) # 1.7334 iqr diagnosis 1
LYVE1_iqr2 = IQR(LYVE1_2) # 3.592694 iqr diagnosis 2
LYVE1_iqr3 = IQR(LYVE1_3) # 9.481684 iqr diagnosis 3

#HISTOGRAMS 
#library(MASS)
#truehist(LYVE1_1, nbins = "FD", xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL') 
#truehist(LYVE1_2, nbins = "FD", xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL')
#truehist(LYVE1_3, nbins = "FD", xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL')

par(mfrow = c(1,3)) #QUA SI VEDE MOLTO BENE L'ASIMMETRIA DELLA CURVA #-> OUTLIERS
hist(LYVE1_1, xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL', col ='#50C878')
hist(LYVE1_2, xlab = 'LYVE1 expression', main = 'LYVE1 BENIGN', col = '#B284BE')
hist(LYVE1_3, xlab = 'LYVE1 expression', main = 'LYVE1 MALIGNANT', col ='#FE0000')
dev.off()

qqnorm(dataset$LYVE1_Norm,main='Q-Q plot LYVE1_NORM',ylab='Empirical quantiles',xlab='Theoretical quantiles')
qqline(dataset$LYVE1_Norm,col='red')

#PER NIENTE GAUSSIANI!!!!

# Shapiro-Wilk test for normality
# H0: data comes from a normal distribution
shapiro.test(dataset$LYVE1_Norm) #il test di Shapiro-Wilk rifiuta l'ipotesi di normalità


#### REG1B ####
# Description an analysis of: REG1B
reg1b_1 = dataset$REG1B_Norm[dataset$diagnosis == 1] #reg1b normalised values for DIAGNOSIS 1
reg1b_2 = dataset$REG1B_Norm[dataset$diagnosis == 2] #reg1b normalised values for DIAGNOSIS 2
reg1b_3 = dataset$REG1B_Norm[dataset$diagnosis == 3] #reg1b normalised values for DIAGNOSIS 3

summary (reg1b_1)
summary (reg1b_2)
summary (reg1b_3)

# MEAN 
reg1b_m1 = mean (reg1b_1) #58.49999 mean DIAGNOSIS 1
reg1b_m2 = mean (reg1b_2) #106.6098 mean DIAGNOSIS 2
reg1b_m3 = mean (reg1b_3) #346.6593 mean DIAGNOSIS 3

#MEDIAN 
reg1b_med1 = median (reg1b_1) #28.89873 median DIAGNOSIS 1
reg1b_med2 = median (reg1b_2) #34.59517 median DIAGNOSIS 2
reg1b_med3 = median (reg1b_3) #201.3776 median DIAGNOSIS 3

#QUANTILES
reg1b_q1 = quantile(reg1b_1) #quantiles DIAGNOSIS 1
reg1b_q1
reg1b_q2 = quantile(reg1b_2) #quantiles DIAGNOSIS 2
reg1b_q2
reg1b_q3 = quantile (reg1b_3) #quantiles DIAGNOSIS 3
reg1b_q3

#VARIANCE 
reg1b_var1 = var(reg1b_1) 
reg1b_var2 = var(reg1b_2) 
reg1b_var3 = var(reg1b_3) 

#STANDARD DEVIATION 
reg1b_sd1 = sqrt(reg1b_var1) 
reg1b_sd2 = sqrt(reg1b_var2) 
reg1b_sd3 = sqrt(reg1b_var3) 

#INTERQUANTILE RANGE 
reg1b_iqr1 = IQR(reg1b_1)#56.01297 IQR DIAGNOSIS 1
reg1b_iqr2 = IQR(reg1b_2) #79.95126 IQR DIAGNOSIS 2
reg1b_iqr3 = IQR(reg1b_3) #370.2075 IQR DIAGNOSIS 3

#HISTOGRAMS
#library(MASS)
#truehist(reg1b_1, nbins = "FD") #FD sta per Freedman-Diaconis, una regola per scegliere automaticamente la larghezza delle barre (bin width) di un istogramma.
#truehist(reg1b_2, nbins = "FD")
#truehist(reg1b_3, nbins = "FD")

par(mfrow = c(1,3))
hist(reg1b_1, xlab = 'REG1B expression', main = 'REG1B CONTROL', col ='#50C878')
hist(reg1b_2, xlab = 'REG1B expression', main = 'REG1B BENIGN', col = '#B284BE')
hist(reg1b_3, xlab = 'REG1B expression', main = 'REG1B MALIGNANT', col ='#FE0000')
dev.off()

#### TFF1  ####
# Description an analysis of: TFF1
TFF1_1 = dataset$TFF1_Norm[dataset$diagnosis == 1]
TFF1_2 = dataset$TFF1_Norm[dataset$diagnosis == 2]
TFF1_3 = dataset$TFF1_Norm[dataset$diagnosis == 3]

summary(TFF1_1)
summary(TFF1_2)
summary(TFF1_3)

# MEAN 
TFF1_m1 = mean(TFF1_1) 
TFF1_m2 = mean(TFF1_2) 
TFF1_m3 = mean(TFF1_3) 

#MEDIAN
TFF1_med1 = median(TFF1_1) 
TFF1_med2 = median(TFF1_2) 
TFF1_med3 = median(TFF1_3) 

#QUANTILES
TFF1_q1 = quantile(TFF1_1) # quantiles diagnosis 1
TFF1_q1
TFF1_q2 = quantile(TFF1_2) # quantiles diagnosis 2
TFF1_q2
TFF1_q3 = quantile(TFF1_3) # quantiles diagnosis 3
TFF1_q3

#VARIANCE
TFF1_var1 = var(TFF1_1) 
TFF1_var2 = var(TFF1_2) 
TFF1_var3 = var(TFF1_3) 

#STANDARD DEVIATION 
TFF1_sd1 = sd(TFF1_1) 
TFF1_sd2 = sd(TFF1_2) 
TFF1_sd3 = sd(TFF1_3) 

#INTERQUANTILE RANGE
TFF1_iqr1 = IQR(TFF1_1) 
TFF1_iqr2 = IQR(TFF1_2) 
TFF1_iqr3 = IQR(TFF1_3) 

#HISTOGRAMS
#library(MASS)
#truehist(TFF1_1, nbins = "FD") 
#truehist(TFF1_2, nbins = "FD")
#truehist(TFF1_3, nbins = "FD")

par(mfrow = c(1,3))
hist(TFF1_1, xlab = 'TFF1 expression', main = 'TFF1 CONTROL', col ='#50C878')
hist(TFF1_2, xlab = 'TFF1 expression', main = 'TFF1 BENIGN', col = '#B284BE')
hist(TFF1_3, xlab = 'TFF1 expression', main = 'TFF1 MALIGNANT', col ='#FE0000')
dev.off()


#CHECKIAMO ANCHE DAL BOXPLOT PER GLI OUTLIERS

box_lyve = boxplot(LYVE1_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'LYVE1 expression')
legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
box_lyve$out
box_lyve_groups = as.numeric(box_lyve$group)
#nel primo gruppo non abbiamo outliers
grp_num <- as.numeric(dataset$diagnosis)

out_labels <- sapply(seq_along(box_lyve$out), function(i) {
  matches <- which(
    grp_num == box_lyve_groups[i] &
      !is.na(dataset$LYVE1_Norm) &
      abs(dataset$LYVE1_Norm - box_lyve$out[i]) < .Machine$double.eps^0.5
  )
  paste(length(rownames(dataset)[matches]), collapse = ",")
})

# Aggiunge le etichette accanto ai punti outlier #IN DIAGNOSI 2 ABBIAMO 40 PUNTI CON LO STESSO VALORE DI LYVE 1
text(
  x = box_lyve_groups,
  y = box_lyve$out,
  labels = out_labels,
  pos = 3,      # 1=sotto, 2=sinistra, 3=sopra, 4=destra
  cex = 0.45,   # dimensione testo
  col = "black"
)

# Per tutti gli outlier trovati in box_lyve$out
idx_all_LYVE <- sort(unique(unlist(lapply(seq_along(box_lyve$out), function(i) {
  which(
    grp_num == box_lyve_groups[i] &
      !is.na(dataset$LYVE1_Norm) &
      dataset$LYVE1_Norm == box_lyve$out[i]
  )
}))))

idx_all_LYVE
rows_out_lyve1 = rownames(dataset)[idx_all_LYVE]


box_reg = boxplot(REG1B_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'REG1B expression')
legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
box_reg$out
box_reg_groups = as.numeric(box_reg$group)

idx_all_REG <- sort(unique(unlist(lapply(seq_along(box_reg$out), function(i) {
  which(
    grp_num == box_reg_groups[i] &
      !is.na(dataset$REG1B_Norm) &
      dataset$REG1B_Norm == box_reg$out[i]
  )
}))))

idx_all_REG
rows_out_reg1b = rownames(dataset)[idx_all_REG]


box_tff = boxplot(TFF1_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'TFF1 expression')
legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
box_tff$out
box_tff_groups = as.numeric(box_tff$group)

idx_all_TFF <- sort(unique(unlist(lapply(seq_along(box_tff$out), function(i) {
  which(
    grp_num == box_tff_groups[i] &
      !is.na(dataset$TFF1_Norm) &
      dataset$TFF1_Norm == box_tff$out[i]
  )
}))))

idx_all_TFF
rows_out_tff1 = rownames(dataset)[idx_all_TFF]

#IDEA: ESCLUDO I SAMPLES CHE SONO OUTLIERS PER TUTTI E TRE I BIOMARCATORI
rows_out_all <- Reduce(
  intersect,
  list(rows_out_lyve1, rows_out_tff1, rows_out_reg1b)
)

rows_out_all #ce n'è solo 1 #S388

#DUNQUE, ESCLUDIAMO TUTTI GLI OUTLIERS 
rows_out_unione <- Reduce(
  union,
  list(rows_out_lyve1, rows_out_tff1, rows_out_reg1b)
)#QUI, union() rimuove automaticamente i duplicati e restituisce un vettore con i soli elementi unici presenti in almeno uno degli insiemi passati.

length(rows_out_unione) #91
rows_out_unione

dataset_clean <- dataset[!(rownames(dataset) %in% rows_out_unione), ]


#provo a rifare grafici
par(mfrow = c(1,3)) 
hist(dataset_clean$LYVE1_Norm[dataset_clean$diagnosis == 1], xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL', col ='#50C878')
hist(dataset_clean$LYVE1_Norm[dataset_clean$diagnosis == 2], xlab = 'LYVE1 expression', main = 'LYVE1 BENIGN', col = '#B284BE')
hist(dataset_clean$LYVE1_Norm[dataset_clean$diagnosis == 3], xlab = 'LYVE1 expression', main = 'LYVE1 MALIGNANT', col ='#FE0000')
dev.off()

par(mfrow = c(1,3)) #QUA ISTOGRAMMA VIENE MOLTO MEGLIO
hist(dataset_clean$REG1B_Norm[dataset_clean$diagnosis == 1], xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL', col ='#50C878')
hist(dataset_clean$REG1B_Norm[dataset_clean$diagnosis == 2], xlab = 'LYVE1 expression', main = 'LYVE1 BENIGN', col = '#B284BE')
hist(dataset_clean$REG1B_Norm[dataset_clean$diagnosis == 3], xlab = 'LYVE1 expression', main = 'LYVE1 MALIGNANT', col ='#FE0000')
dev.off()

par(mfrow = c(1,3)) #ANCHE QUA ISTOGRAMMA VIENE MOLTO MEGLIO
hist(dataset_clean$TFF1_Norm[dataset_clean$diagnosis == 1], xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL', col ='#50C878')
hist(dataset_clean$TFF1_Norm[dataset_clean$diagnosis == 2], xlab = 'LYVE1 expression', main = 'LYVE1 BENIGN', col = '#B284BE')
hist(dataset_clean$TFF1_Norm[dataset_clean$diagnosis == 3], xlab = 'LYVE1 expression', main = 'LYVE1 MALIGNANT', col ='#FE0000')
dev.off()

shapiro.test(dataset_clean$LYVE1_Norm) #NON NORMALE
shapiro.test(dataset_clean$REG1B_Norm) #0.03701 #deviazione dalla normalità statisticamente significativa ma molto lieve (alpha=0.05)
shapiro.test(dataset_clean$TFF1_Norm) # 0.08134 #IL test di Shapiro-Wilk non rifiuta l'ipotesi di normalità

qqnorm(dataset_clean$LYVE1_Norm,main='Q-Q plot LYVE1_NORM',ylab='Empirical quantiles',xlab='Theoretical quantiles')
qqline(dataset_clean$LYVE1_Norm,col='red') #still not normal
qqnorm(dataset_clean$REG1B_Norm,main='Q-Q plot LYVE1_NORM',ylab='Empirical quantiles',xlab='Theoretical quantiles')
qqline(dataset_clean$REG1B_Norm,col='red') #BENE
qqnorm(dataset_clean$TFF1_Norm,main='Q-Q plot LYVE1_NORM',ylab='Empirical quantiles',xlab='Theoretical quantiles')
qqline(dataset_clean$TFF1_Norm,col='red') #BENE


#DA QUA IN POI CONSIDERO IL DATASET CLEAN!!!!!!!!!!
#sono arrivata qua !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


#### other notes below ####
#before inference fai il

#qqplot plots mt data with respect to theoretical quantiles of standard gaussian and empirical quantiles. if we are doing inference for 4 variables, plot qq plot for all variables altogethe
#se sono esattamente sulla linea allora potrei dire che sono simulated
#look at qqplot pvalue to see if we can reject or not gaussianity

#se i dati sono simmetrici, allora posso fare una two sided----? sì
#any transformation makes them gaussian (la log dovrebbe averli fatti più gaussian)


#we can perform a z-test with the following command:
#QUA PERò SIGMA SQUARED IS KNOWN
library(BSDA)
z.test(data.sim, mu=150, sigma.x=3, alternative='two.sided', conf.level=0.95)
#mean and variance unknown => t interval

#shapiro.test(resdualdilinear regression) #shapiro test is not on residuals, il qq plot anche sui residui , lo trovo nel plot del modello fittato
##
# EXERCISE 5 #
##

#### HYPOTHESIS TEST ON DIFFERENCE BETWEEN TWO MEANS 
#### IN PAIRED SAMPLES ( e vedi anche EXERCISE 6)
###### # Shapiro-Wilk test   for normality
# H0: data comes from a normal distribution #

#par (mfrow = c(2,2))
#plot(modello) per fare la diagnostica #have a look at warnings per le leve tagliate
#vedi se c'è un pattern nei residuals (residuals vs fitted value), dovrebbero essere scatterati a random
#se un punto è una lavarage alta, considera se va fuori dalla mia cooks distance o meno...comunque consideralo carefully

#rimuovo outliers round 1 OK, poi dopo la diagnostica per la regressione serve comunque per vedere perchè potrebbero essere ancora outliers
#tolgo una riga at a time quando sto facendo un multiple linear model e ho delle variabili non significative nel modello [questa sarebbe backward selection]
#covariata con pvalue piu alto oppure che mi da una minor diminuzione dell'r sqaured (metodi stepwise, forward e backwards)


#anova l'ha fatta!!! es. lab4 
#HO two tests are equivalent. se p value high i have no reason that one performs better than another
#posso anche fare l'interazione tra variabili.... INTERESSANTE! x1:x2
#vedi bene se magari outliers sono in realtà osservazioni sensate o meno.. non dovrebbe essere il nostro caso
#huge residuals dalla dignostica => clearly they are outliers

#confidence interval on the mean without looking at the regression part can be done without checking for gaussianity if i have a lot of points with predict ="confidence"
#confidence e prediction interval possono essere fatti sulla prediction solo se i residuals superano il shapiro test, ovvero se sono normali

#at the end consider backtransformation of the data







