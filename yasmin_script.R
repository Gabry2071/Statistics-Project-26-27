# Summarizing data and descriptive analysis
# For each of the 3 biomarkers: mean, median, quantiles, variance, standard deviation,range,interqaurtile range, histogram (dati numerici continui)
# questi calcoli vanno fatti per diagnosi

##TROVATE I DATI GIA' NORMALIZZATI NELLE RISPETTIVE COLONNE FILE EXCEL
#La normalizzazione dei dati dei biomarcatori urinari per l'adenocarcinoma duttale pancreatico (PDAC) rispetto alla creatinina è un passaggio fondamentale per correggere la naturale variabilità della concentrazione delle urine tra i pazienti e nei diversi momenti della giornata. [1, 2]
#Senza questo processo, i test di screening o diagnosi precoce basati su pannelli urinari (come il noto pannello a tre biomarcatori LYVE1, REG1B e TFF1) produrrebbero falsi positivi o falsi negativi dovuti semplicemente a quanto il paziente ha bevuto. [1, 2])

options(scipen = 999)
#Ragazzi mi raccomando una volta che scrivete,usatae funzioni o quelloche volete COMMENTATE!!! il codice che avete fatto
#anche ragionamenti e step per arrivare alla funzione usata o altro (so che non ha senso per ora, ma è buona prassi)


#### Importing the dataset ####
###Download il file R dalla repository e inseriscilo nella tua cartella di lavoro
###In R, vai su SESSION > SET WORKING DIRECTORY > CHOOSE DIRECTORY > SELEZIONA LA TUA CARTELLA DI LAVORO 
###The following code should work anche per voi, basta che settate la vostra working directory come sopra :)

#install.packages("readxl")
#library(readxl)

#install.packages("dplyr")
#install.packages("ggplot2")
#install.packages("ggsignif")

library(dplyr)
#library(tidyr)
library(ggplot2)
#library(EnhancedVolcano)
library(ggsignif)

dataset = read.csv("Debernardi et al 2020 data.csv", header=TRUE, row.names=1, check.names = FALSE)
#this is the complete raw dataset

#questo per eliminare la diagonale del plot (prima presentazione progetto)
dataset <- dataset[-which(abs(dataset$TFF1 / (1000 * dataset$LYVE1) - 1) < 1e-5), ]

##important to state we are dealing with NUMBERS
dataset$LYVE1 <- as.numeric(dataset$LYVE1)
dataset$creatinine <- as.numeric(dataset$creatinine)
dataset$REG1B <- as.numeric(dataset$REG1B)
dataset$TFF1 <- as.numeric(dataset$TFF1)

dataset$diagnosis <- factor(
  dataset$diagnosis,
  levels = c("1", "2", "3"),
  #ordered = TRUE
) #3 Control < Intermedio < Maligno

dataset$sex <- as.factor(dataset$sex) #2 levels: F M

#class(dataset$age) "integer"

##Creating columns for normalized values (and log transformed)
dataset$LYVE1_Norm <- log(dataset$LYVE1 / dataset$creatinine)
dataset$REG1B_Norm <- log(dataset$REG1B / dataset$creatinine)
dataset$TFF1_Norm <- log(dataset$TFF1 / dataset$creatinine)

#check if there are NA values in the dataset (should be handled carefully)
#anyNA(dataset) #FALSE, (luckily) there are no NAs in the dataset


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

par(mfrow = c(1,3))
hist(LYVE1_1, xlab = 'LYVE1 expression', main = 'LYVE1 CONTROL', col ='#50C878')
hist(LYVE1_2, xlab = 'LYVE1 expression', main = 'LYVE1 BENIGN', col = '#B284BE')
hist(LYVE1_3, xlab = 'LYVE1 expression', main = 'LYVE1 MALIGNANT', col ='#FE0000')
dev.off()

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



####  BOXPLOTS ####

# boxplot(LYVE1_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'LYVE1 expression')
# legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
# 
# boxplot(REG1B_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'REG1B expression')
# legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
# 
# boxplot(TFF1_Norm ~ diagnosis, data=dataset, col = c('#50C878', '#B284BE', '#FE0000'), ylab= 'TFF1 expression')
# legend("bottomright", legend = c("Control", "Benign", "Malignant"), fill = c('#50C878', '#B284BE', '#FE0000'), bty='n')
# 
# dev.off()

create_boxplot <- function(data, y_var) {
  ggplot(data, aes(x = diagnosis, y = .data[[y_var]], fill = diagnosis)) +
    geom_boxplot(outlier.shape = NA, alpha = 0.8) +
    scale_fill_manual(values = c('#50C878', '#B284BE', '#FE0000')) +
    labs(y = y_var, x = "Diagnosis") +
    theme_classic() +
    theme(legend.position = "none")
}

create_boxplot(dataset, "LYVE1_Norm")

create_boxplot(dataset, "TFF1_Norm")
# ggplot(dataset, aes(x = diagnosis, y = LYVE1_Norm, fill = diagnosis)) +
#   # geom_boxplot con outlier.shape = NA per nascondere i punti fuori dai baffi
#   geom_boxplot(outlier.shape = NA, alpha = 0.8) +
#   
#   # I tuoi colori personalizzati per i gruppi
#   scale_fill_manual(values = c('#50C878', '#B284BE', '#FE0000')) +
#   
#   # Etichetta asse Y come richiesto
#   labs(y = "LYVE1 expression", x = "Diagnosis") +
#   
#   # Tema pulito
#   theme_classic() +
#   theme(legend.position = "none")


####OUTLIERS COMUNI####
# Funzione per trovare le righe considerate outliers per una specifica variabile Y
trova_outliers_boxplot <- function(data, y_var, group_var) {
  data %>%
    group_by(.data[[group_var]]) %>%
    filter(
      .data[[y_var]] %in% boxplot.stats(.data[[y_var]])$out
    )
}

trova_righe_con_indice <- function(data, y_var, group_var) {
  data %>%
    mutate(indice_riga = row_number()) %>%
    group_by(.data[[group_var]]) %>%
    filter(
      .data[[y_var]] %in% boxplot.stats(.data[[y_var]])$out
    )
}

out_1 <- trova_righe_con_indice(dataset, "LYVE1_Norm", "diagnosis")
out_2 <- trova_righe_con_indice(dataset, "REG1B_Norm", "diagnosis")
out_3 <- trova_righe_con_indice(dataset, "TFF1_Norm", "diagnosis")

# Supponendo che il tuo dataset abbia una colonna 'id_paziente', 
# puoi vedere quali ID sono presenti in tutte e tre le liste di outliers:
comuni_1_2 <- intersect(out_1$id_paziente, out_2$id_paziente)
tutti_comuni <- intersect(comuni_1_2, out_3$id_paziente)

print(paste("Pazienti outliers in tutte e tre le variabili:", length(tutti_comuni)))

### PARTE SU FOLDGCHANGE CON GRAFICO E HEATMAP ###
### Calcolo Fold Change log2FC per LYVE1 ###
LYVE1_1_log2 = log2((dataset$LYVE1 / dataset$creatinine))[dataset$diagnosis == 1]
LYVE1_2_log2 = log2((dataset$LYVE1 / dataset$creatinine))[dataset$diagnosis == 2]  
LYVE1_3_log2 = log2((dataset$LYVE1 / dataset$creatinine))[dataset$diagnosis == 3]

FC_LYVE1_3vs1 = mean(LYVE1_3_log2)-mean(LYVE1_1_log2)
FC_LYVE1_2vs1 = mean(LYVE1_2_log2)-mean(LYVE1_1_log2)
FC_LYVE1_3vs2 = mean(LYVE1_3_log2)-mean(LYVE1_2_log2)


### Calcolo Fold Change log2FC per REG1B ###
REG1B_1_log2 = log2(dataset$REG1B / dataset$creatinine)[dataset$diagnosis == 1]
REG1B_2_log2 = log2(dataset$REG1B / dataset$creatinine)[dataset$diagnosis == 2]  
REG1B_3_log2 = log2(dataset$REG1B / dataset$creatinine)[dataset$diagnosis == 3]

FC_REG1B_3vs1 = mean(REG1B_3_log2)-mean(REG1B_1_log2)
FC_REG1B_2vs1 = mean(REG1B_2_log2)-mean(REG1B_1_log2)
FC_REG1B_3vs2 = mean(REG1B_3_log2)-mean(REG1B_2_log2)

### Calcolo Fold Change log2FC per TFF1 ###
TFF1_1_log2 = log2(dataset$TFF1 / dataset$creatinine)[dataset$diagnosis == 1]
TFF1_2_log2 = log2(dataset$TFF1 / dataset$creatinine)[dataset$diagnosis == 2]  
TFF1_3_log2 = log2(dataset$TFF1 / dataset$creatinine)[dataset$diagnosis == 3]

FC_TFF1_3vs1 = mean(TFF1_3_log2)-mean(TFF1_1_log2)
FC_TFF1_2vs1 = mean(TFF1_2_log2)-mean(TFF1_1_log2)
FC_TFF1_3vs2 = mean(TFF1_3_log2)-mean(TFF1_2_log2)

### BOXPLOT con FC###
dati_box <- data.frame(
  Biomarker = c(
    rep("LYVE1", length(LYVE1_1_log2) + length(LYVE1_2_log2) + length(LYVE1_3_log2)),
    rep("REG1B", length(REG1B_1_log2) + length(REG1B_2_log2) + length(REG1B_3_log2)),
    rep("TFF1",  length(TFF1_1_log2)  + length(TFF1_2_log2)  + length(TFF1_3_log2))
  ),
  Group = factor(
    c(
      rep("1: Control", length(LYVE1_1_log2)), rep("2: Benign", length(LYVE1_2_log2)), rep("3: PDAC", length(LYVE1_3_log2)),
      rep("1: Control", length(REG1B_1_log2)), rep("2: Benign", length(REG1B_2_log2)), rep("3: PDAC", length(REG1B_3_log2)),
      rep("1: Control", length(TFF1_1_log2)),  rep("2: Benign", length(TFF1_2_log2)),  rep("3: PDAC", length(TFF1_3_log2))
    ),
    levels = c("1: Control", "2: Benign", "3: PDAC")
  ),
  Log2_Value = c(
    LYVE1_1_log2, LYVE1_2_log2, LYVE1_3_log2,
    REG1B_1_log2, REG1B_2_log2, REG1B_3_log2,
    TFF1_1_log2,  TFF1_2_log2,  TFF1_3_log2
  )
)

#Create the data frame for significance brackets and Log2FC annotations
etichette_fc <- data.frame(
  Biomarker = rep(c("LYVE1", "REG1B", "TFF1"), each = 3),
  start = rep(c("1: Control", "2: Benign", "1: Control"), times = 3),
  end   = rep(c("2: Benign",  "3: PDAC",   "3: PDAC"),    times = 3),
  # Vertical height of the brackets above the maximum value in each panel
  y_pos = c(
    max(c(LYVE1_1_log2, LYVE1_2_log2, LYVE1_3_log2)) + c(0.8, 2.2, 3.8),
    max(c(REG1B_1_log2, REG1B_2_log2, REG1B_3_log2)) + c(0.8, 2.2, 3.8),
    max(c(TFF1_1_log2,  TFF1_2_log2,  TFF1_3_log2))  + c(0.8, 2.2, 3.8)
  ),
  # Text displayed above each bracket (rounded to 2 decimal places)
  label = c(
    paste0("log2FC = ", round(FC_LYVE1_2vs1, 2)),
    paste0("log2FC = ", round(FC_LYVE1_3vs2, 2)),
    paste0("log2FC = ", round(FC_LYVE1_3vs1, 2)),
    
    paste0("log2FC = ", round(FC_REG1B_2vs1, 2)),
    paste0("log2FC = ", round(FC_REG1B_3vs2, 2)),
    paste0("log2FC = ", round(FC_REG1B_3vs1, 2)),
    
    paste0("log2FC = ", round(FC_TFF1_2vs1, 2)),
    paste0("log2FC = ", round(FC_TFF1_3vs2, 2)),
    paste0("log2FC = ", round(FC_TFF1_3vs1, 2))
  )
)

# 3. Plot the Boxplots with Log2FC annotations
ggplot(dati_box, aes(x = Group, y = Log2_Value, fill = Group)) +
  geom_boxplot(width = 0.55, alpha = 0.85, outlier.shape = 21, outlier.size = 1.5) +
  # White diamond indicating the MEAN (used to compute Log2FC)
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white", color = "black") +
  # Brackets with Log2FC values
  geom_signif(
    data = etichette_fc,
    aes(xmin = start, xmax = end, annotations = label, y_position = y_pos),
    manual = TRUE,
    textsize = 3.2,
    tip_length = 0.02,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ Biomarker, scales = "free_y") +
  # Expand upper Y-axis margin so the top bracket is not clipped
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  scale_fill_manual(values = c("#50C878", "#B284BE", "#FE0000")) +
  labs(
    title = "Urinary Biomarker Comparison Across Diagnostic Groups",
    subtitle = "Horizontal line = Median | White diamond = Mean | Brackets = Log2 Fold Change",
    x = "",
    y = "Log2 (Biomarker / Creatinine)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 13),
    axis.text.x = element_text(angle = 20, hjust = 1, face = "bold")
  )

#### HEATMAP ####
#Heatmaps  biomarker divisi per le tre diagnosi Control,Benign,Malignant conisderando anche una cor fra età,sesso e diagnosi
# ho rimesso qui le library da chiamare solo per sicurezza nell'esecuzione del codice (si posson commentare out)
library(dplyr)
library(ggplot2)
sex_num <- ifelse(as.character(dataset$sex) %in% c("M", "Male", "1"), 1, 0) #trasformo sex in numerico 0/1
#mo creo i tre gruppi con tute le loro robette

df_Control <- data.frame(  
  Pannello="1:Control",
  LYVE1= LYVE1_1_log2,
  REG1B=REG1B_1_log2,
  TFF1=TFF1_1_log2,
  Age=dataset$age[dataset$diagnosis == 1],
  Sex=sex_num[dataset$diagnosis == 1]
)


df_Benign <- data.frame(  
  Pannello="2:Benign",
  LYVE1= LYVE1_2_log2,
  REG1B=REG1B_2_log2,
  TFF1=TFF1_2_log2,
  Age=dataset$age[dataset$diagnosis == 2],
  Sex=sex_num[dataset$diagnosis == 2]
)


df_Malignant <- data.frame(  
  Pannello="3:Malignant",
  LYVE1= LYVE1_3_log2,
  REG1B=REG1B_3_log2,
  TFF1=TFF1_3_log2,
  Age=dataset$age[dataset$diagnosis == 3],
  Sex=sex_num[dataset$diagnosis == 3]
)


df_diagnosi<-bind_rows(df_Control, df_Benign, df_Malignant)
df_overall<-df_diagnosi %>% mutate(Pannello = "Overall (All)")

df_tutti <- bind_rows(df_overall, df_diagnosi) %>%
  mutate(Pannello = factor(Pannello, levels = c("Overall (All)", "1:Control", "2:Benign", "3:Malignant")))

# Pearson correlation (su Age,Sex, 3 Biomarkers) per tutti e quattro i pannelli
variables <- c("LYVE1", "REG1B", "TFF1", "Age", "Sex")
risultati_pearson <- list()


for (pan in levels(df_tutti$Pannello)) {
  sub_df <- df_tutti %>% filter(Pannello == pan) %>% select(all_of(variables))
  
  for (v1 in variables) {
    for (v2 in variables) {
      test <- cor.test(sub_df[[v1]], sub_df[[v2]], method = "pearson") # p-value calcoloato in questo caso impostando H0:la r(pearson correlation) fra le due variabili sia uguale a 0
      # quindi H1 è r!=0
      r_val <- as.numeric(test$estimate)
      p_val <- test$p.value
      
      sig <- ifelse(v1 == v2, "",
                    ifelse(p_val < 0.001, "***",
                           ifelse(p_val < 0.01,  "**",
                                  ifelse(p_val < 0.05,  "*", ""))))
      
      risultati_pearson[[length(risultati_pearson) + 1]] <- data.frame(
        Pannello = pan,
        Var1 = factor(v1, levels = variables),
        Var2 = factor(v2, levels = rev(variables)),
        r = r_val,
        p = p_val,
        Label = ifelse(v1 == v2, "1.00", paste0(sprintf("%.2f", r_val), sig))
      )
    }
  }
}

tabella_pearson <- bind_rows(risultati_pearson)

# 5. Disegna le 4 Heatmap affiancate
ggplot(tabella_pearson, aes(x = Var1, y = Var2, fill = r)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = Label), size = 3.2, fontface = "bold", color = "black") +
  facet_wrap(~ Pannello, nrow = 1) +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B",
    midpoint = 0, limits = c(-1, 1),
    name = "Pearson r"
  ) +
  coord_fixed() +
  labs(
    title = "Pearson Correlation Matrix: Overall vs Diagnostic Groups",
    subtitle = "Biomarkers, Age, and Sex (0 = Female, 1 = Male) | * p < 0.05 , ** p < 0.01, *** p < 0.001",
    #i valori del p-value per Biomarker vs Biomarker tendono ad essere p<0.05 se abbiamo una correlazione diretta fra i due nello stesso gruppo di pazienti (entrmabi up o down)
    #se fosse maggiore di 0.05 allora sono uno indipendente dall'altro
    #Biomarker vs Sex, dato che abbiamo 0/1 abbiamo due t-test (maschi e femmine) se p<0.05 abbiamo una differenza statistica dell'espressione del biomarker fra maschi e femmine
    # se r>0 più alto negli uomini, se r<0 più alto nelle donne, se p>0.05 allora non abbiamo differenze significative
    #Biomarker vs Age, se p<0.05 allora i livelli cambiano in maniera significativa in base all'età, mentre se p>0.05 l'età non influenza in maniera significativa
    #Sex vs Age abbiamo p>=0.05 e r vicino a 0 allora uomini e donne hannostessa età media(campione bilanciato)
    #p<0.05 sbilanciamento dell'età nei due sessi se r>0 gli uomini sono mediamente più anziani, se r<0 donne sono mediamente più anziane 
    x = "",
    y = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(face = "bold", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
    axis.text.y = element_text(face = "bold"),
    panel.grid = element_blank()
  )

# Nel pannello Overall (All) hai tutti i pazienti messi insieme (N grande), quindi il test ha molta potenza statistica e anche un 
# r piccolo (es. 0.20) risulta significativo (***).
# Nei singoli gruppi (Control, Benign, Malignant), avendo meno pazienti lo stesso identico valore di r=0.20 potrebbe non avere asterischi
# gli asterischi sono la significatività del dato rapportato alla r e al numeor di pazienti


#### SCATTERPLOTS, VARIANCE AND COVARIANCE PAIRWISE ####
#colors=rep(NA, now(patients))
#colors[SEX =='female']==pink

#usa pairs per affiancare gli scatterplots
which (sex %in% boxplottotaleoutliers)

scatter_jitter_gg <- function(x_var, y_var, amount = 0.2) {
  xlabel = deparse(substitute(x_var))
  ylabel = deparse(substitute(y_var))
  
  df = data.frame(x_var, y_var)
  
  model <- lm(y_var ~ x_var)
  LmEquation <- sprintf("y = %.3fx %+.3f", coef(model)[2], coef(model)[1])
  Corr <- sprintf("Cor: %.3f", cor(x_var, y_var, use = "complete.obs"))
  
  
  ggplot(df, aes(x = x_var, y = y_var)) +
    #jittering points
    geom_jitter(width = amount, height = amount, color='#9966CC', size=2.5, alpha=0.8) +
    # Retta di regressione lineare (calcolata sui dati reali, non sui punti spostati)
    geom_smooth(method = "lm", color ='#ED1B24', fill = '#FA8072', alpha = 0.25, level = 0.99, linewidth = 1.2) +
    # Testo per equazione e correlazione in basso a sinistra
    annotate("text", x = -4, y = 2, label = LmEquation, 
             color = "red", size = 5, fontface = "bold") +
    annotate("text", x = 0, y = -4, label = Corr,
             hjust = -0.1, vjust = -0.8, color = "blue", size = 5, fontface = "bold") +
    labs(x=xlabel, y=ylabel)+
    theme_classic()
}

scatter_jitter_gg(LYVE1_1, reg1b_1)

#cose che secondo me dovremmo considerare: 
# quei punti jitterati fanno comunque un gruppo a sè, dovremmo forse analizzarli separatamente (for sure influiscono sulla correlazione)? Oppure aumentare il noise (se possibile)?
# metterei l'equazione della retta di regressione nel grafico degli scatterplots
# nella narrazione: rendere chiaro che questo è per vedere se una variabile può essere correlata all'altra, quindi potenzialmente se a livello clinico/industriale abbiamo solo bisogno di una delle due (ma we need a test, questa roba è feature selection in realtà, quindi teniamola in sospeso, dobbiamo capire come rephrasarla)

# Jittering per rendere visibili i punti sovrapposti
set.seed(123)

scatter_jitter <- function(x, y, ...) {
  plot(jitter(x, amount = 0.2),
       jitter(y, amount = 0.2), ...)
}

### CONTROL
## LYVE1 vs REG1B

cor1 = cor(LYVE1_1, reg1b_1) 
cov(LYVE1_1, reg1b_1) 

scatter_jitter(LYVE1_1, reg1b_1, 
               col = 'steelblue', pch = 19, 
               xlab = "LYVE1", ylab = "REG1B", main = "CONTROL")

text(x = par("usr")[2],  
     y = par("usr")[3],  
     labels = paste("Cor:", round(cor1, 3)),
     adj = c(1, -0.5),   
     cex = 1.2,
     col = "blue")

abline(lm(reg1b_1 ~ LYVE1_1), col = "red", lwd = 2)


## LYVE1 vs TFF1
scatter_jitter(LYVE1_1, TFF1_1, col = '#FF1DCE', pch = 19,
               xlab = "LYVE1", ylab = "TFF1",
               main = "CONTROL")

cor(LYVE1_1, TFF1_1)
cov(LYVE1_1, TFF1_1) 

text(x = 0,  
     y = 0,  
     labels = paste("Cor:", round(cor(LYVE1_1, TFF1_1), 3)),
     adj = c(0, 0.5),   
     cex = 1.2,
     col = "blue")

abline(lm(TFF1_1 ~ LYVE1_1), col="red", lwd=2)

## REG1B vs TFF1
# qua il grafico meglio!!!
scatter_jitter(reg1b_1, TFF1_1, col = '#FF5800', pch=19,
               xlab = "REG1B", ylab = "TFF1",
               main = "CONTROL")

cor(reg1b_1, TFF1_1)
cov(reg1b_1, TFF1_1)

text(x = 0,  
     y = 0,  
     labels = paste("Cor:", round(cor(reg1b_1, TFF1_1), 3)),
     adj = c(3, 0.5),   
     cex = 1.2,
     col = "blue")

abline(lm(TFF1_1 ~ reg1b_1), col="red", lwd=2)

#################### BENIGN
# LYVE1 vs REG1B
scatter_jitter(LYVE1_2, reg1b_2, col ='steelblue', pch=19,
               xlab = "LYVE1", ylab = "REG1B",
               main = "BENIGN")

cor(LYVE1_2, reg1b_2) 
cov(LYVE1_2, reg1b_2) 

text(x = 0,  
     y = 0,  
     labels = paste("Cor:", round(cor(LYVE1_2, reg1b_2), 3)),
     adj = c(0, 1),   
     cex = 1.2,
     col = "blue")

abline(lm(reg1b_2 ~ LYVE1_2), col="red", lwd=2)

# LYVE1 vs TFF1
scatter_jitter(LYVE1_2, TFF1_2, col = '#FF1DCE', pch = 19,
               xlab = "LYVE1", ylab = "TFF1",
               main = "BENIGN")

cor(LYVE1_2, TFF1_2)
cov(LYVE1_2, TFF1_2)

text(x = 0,  
     y = 0,  
     labels = paste("Cor:", round(cor(LYVE1_2, TFF1_2), 3)),
     adj = c(0, 1),   
     cex = 1.2,
     col = "blue")

abline(lm(TFF1_2 ~ LYVE1_2), col="red", lwd=2)

# REG1B vs TFF1
scatter_jitter(reg1b_2, TFF1_2, col = '#FF5800', pch=19,
               xlab = "REG1B", ylab = "TFF1",
               main = "BENIGN")

cor(reg1b_2, TFF1_2)
cov(reg1b_2, TFF1_2)

text(x = 0,  
     y = 0,  
     labels = paste("Cor:", round(cor(reg1b_2, TFF1_2), 3)),
     adj = c(0, 1),   
     cex = 1.2,
     col = "blue")

abline(lm(TFF1_2 ~ reg1b_2), col="red", lwd=2)

############### MALIGNANT

#comando per metterli in 3: par(mfrow = c(1,3))

# LYVE1 vs REG1B
scatter_jitter(LYVE1_3, reg1b_3, col ='steelblue', pch=19,
               xlab = "LYVE1", ylab = "REG1B",
               main = "MALIGNANT")

cor(LYVE1_3, reg1b_3)
cov(LYVE1_3, reg1b_3)

legend("topleft",
       legend = paste("Cor:", round(cor(LYVE1_3, reg1b_3), 3)),
       bty = "n",
       cex = 1.2,
       text.col = "blue")

abline(lm(reg1b_3 ~ LYVE1_3), col="red", lwd=2)

# LYVE1 vs TFF1
scatter_jitter(LYVE1_3, TFF1_3, col = '#FF1DCE', pch = 19,
               xlab = "LYVE1", ylab = "TFF1",
               main = "MALIGNANT")

cor(LYVE1_3, TFF1_3)
cov(LYVE1_3, TFF1_3)

legend("topleft",
       legend = paste("Cor:", round(cor(LYVE1_3, TFF1_3), 3)),
       bty = "n",
       cex = 1.2,
       text.col = "blue")

abline(lm(TFF1_3 ~ LYVE1_3), col="red", lwd=2)

# REG1B vs TFF1
scatter_jitter(reg1b_3, TFF1_3, col = '#FF5800', pch=19,
               xlab = "REG1B", ylab = "TFF1",
               main = "MALIGNANT")

cor(reg1b_3, TFF1_3)
cov(reg1b_3, TFF1_3)

legend("topleft",
       legend = paste("Cor:", round(cor(reg1b_3, TFF1_3), 3)),
       bty = "n",
       cex = 1.2,
       text.col = "blue")

abline(lm(TFF1_3 ~ reg1b_3), col="red", lwd=2)


#### INFERENTIAL STATS ####



############   LINEAR REGRESSION   ############
#la prossima come idea per matrice di scatterplot con regressione lineare
#la metto tutta come commento per ora (file esempio caricato come )

# pairs(dataset[dataset$diagnosis == 1,
#               c("LYVE1_Norm", "REG1B_Norm", "TFF1_Norm")],
#       panel = function(x, y, ...) {
#         points(x, y)
#         
#         # Calcolo della regressione lineare
#         modello = lm(y ~ x)
#         
#         # Disegno della retta
#         abline(modello, col = "red")
#         
#         # Intercetta e pendenza
#         a = coef(modello)[1]
#         b = coef(modello)[2]
#         
#         # Equazione con 6 cifre significative
#         legend("topright",
#                legend = sprintf("y = %.6g %+.6g x", a, b),
#                bty = "o", cex = 0.9)
#       },
#       main = "CONTROL")




########## NULL HYPOTHESIS: confronti a coppie fra le medie ##########
# Richiede la sezione "Importing the dataset" (dataset con diagnosis, age, sex e le colonne *_Norm)
# Sostituisce il vecchio blocco t.test + Holm.
install.packages(c("dplyr", "ggplot2", "sandwich", "lmtest", "emmeans"))  # una volta sola
library(dplyr)
library(ggplot2)

biomarkers <- c("LYVE1", "REG1B", "TFF1")

# Copia di lavoro: non modifichiamo "dataset", così il resto dello script resta uguale
dat <- dataset
dat$group <- factor(dat$diagnosis, levels = c("1", "2", "3"),
                    labels = c("Control", "Benign", "PDAC"))

# Le tre coppie: la differenza è sempre "secondo gruppo - primo gruppo"
pairs_list <- list(c("Control", "Benign"), c("Control", "PDAC"), c("Benign", "PDAC"))
pair_names <- sapply(pairs_list, function(p) paste(p[2], "-", p[1]))


#### 0. I gruppi sono confrontabili per età e sesso? ####
# Se i PDAC sono più anziani, una differenza nel biomarcatore potrebbe dipendere (in parte) dall'età.
dat %>%
  group_by(group) %>%
  summarise(n = n(), mean_age = mean(age), sd_age = sd(age), perc_male = 100 * mean(sex == "M"))

# H0: l'età media è uguale nei due gruppi (Welch a coppie, correzione Holm)
pairwise.t.test(dat$age, dat$group, pool.sd = FALSE, p.adjust.method = "holm")

# H0: sesso e diagnosi sono indipendenti (il sesso è categorico: chi-quadro, non t-test)
chisq.test(table(dat$group, dat$sex))


#### 1. Test non aggiustati: H0: media(gruppo A) = media(gruppo B) ####
# Welch t-test: NON assume varianze uguali (le nostre SD sono molto diverse fra i gruppi).
# Bilaterale: H1 è "le medie sono diverse", in qualsiasi direzione.
# conf.level = 1 - 0.05/9: intervalli corretti per 9 confronti (Bonferroni), usati nel grafico.
n_tests <- length(biomarkers) * length(pairs_list)
conf    <- 1 - 0.05 / n_tests

unadjusted <- do.call(rbind, lapply(biomarkers, function(b) {
  y <- dat[[paste0(b, "_Norm")]]
  do.call(rbind, lapply(seq_along(pairs_list), function(i) {
    a  <- y[dat$group == pairs_list[[i]][1]]
    z  <- y[dat$group == pairs_list[[i]][2]]
    tt <- t.test(z, a, conf.level = conf)
    data.frame(Biomarker = b, Comparison = pair_names[i], Model = "Unadjusted (Welch)",
               diff = mean(z) - mean(a), low = tt$conf.int[1], high = tt$conf.int[2],
               p = tt$p.value,
               p_wilcox = wilcox.test(z, a)$p.value)  # controllo non parametrico
  }))
}))


#### 2. Test aggiustati per età e sesso (modello lineare / ANCOVA) ####
# biomarcatore = intercetta + diagnosi + età + sesso + errore
# H0: a parità di età e sesso, la media è uguale nei due gruppi.
# vcovHC "HC3": errori standard robusti a varianze diverse (stessa logica del Welch).
models <- lapply(setNames(biomarkers, biomarkers), function(b)
  lm(reformulate(c("group", "age", "sex"), response = paste0(b, "_Norm")), data = dat))

# Effetto di età e sesso: H0: coefficiente = 0
for (b in biomarkers) {
  cat("\n=====", b, "=====\n")
  print(lmtest::coeftest(models[[b]], vcov. = sandwich::vcovHC(models[[b]], type = "HC3")))
}

adjusted <- do.call(rbind, lapply(biomarkers, function(b) {
  m   <- models[[b]]
  emm <- emmeans::emmeans(m, "group", vcov. = sandwich::vcovHC(m, type = "HC3"))
  # "revpairwise" produce: Benign - Control, PDAC - Control, PDAC - Benign
  ct  <- emmeans::contrast(emm, method = "revpairwise", adjust = "none")
  res <- as.data.frame(summary(ct, infer = c(TRUE, TRUE), level = conf, adjust = "none"))
  data.frame(Biomarker = b, Comparison = as.character(res$contrast), Model = "Adjusted (age + sex)",
             diff = res$estimate, low = res$lower.CL, high = res$upper.CL,
             p = res$p.value, p_wilcox = NA)
}))


#### 3. Correzione per test multipli e tabella finale ####
# Con 9 test a 0.05 il rischio di almeno un falso positivo è alto: Holm lo controlla.
# La correzione è fatta separatamente nelle due famiglie di 9 test.
results <- rbind(unadjusted, adjusted) %>%
  group_by(Model) %>%
  mutate(p_holm = p.adjust(p, method = "holm"),
         p_wilcox_holm = ifelse(is.na(p_wilcox), NA, p.adjust(p_wilcox, method = "holm"))) %>%
  ungroup() %>%
  mutate(
    Decision   = ifelse(p_holm < 0.05, "Reject H0", "Fail to reject H0"),
    # Da log naturale a log2, per essere coerenti con i vostri boxplot (p-value invariati)
    log2FC     = diff / log(2),
    log2FC_low = low  / log(2),
    log2FC_high = high / log(2),
    Comparison = factor(Comparison, levels = rev(pair_names)),
    Model      = factor(Model, levels = c("Unadjusted (Welch)", "Adjusted (age + sex)"))
  )

print(as.data.frame(results[, c("Biomarker", "Comparison", "Model", "log2FC",
                                "log2FC_low", "log2FC_high", "p_holm",
                                "p_wilcox_holm", "Decision")]), digits = 3)


#### 4. GRAFICO PRINCIPALE: differenze fra le medie con intervalli di confidenza ####
# La linea tratteggiata a 0 È l'ipotesi nulla: se l'intervallo la attraversa, non rifiutiamo H0.
p_forest <- ggplot(results, aes(x = log2FC, y = Comparison, colour = Model, shape = Decision)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = log2FC_low, xmax = log2FC_high), width = 0.2,
                orientation = "y", position = position_dodge(width = 0.6)) +
  geom_point(size = 3, fill = "white", position = position_dodge(width = 0.6)) +
  facet_wrap(~ Biomarker) +
  scale_colour_manual(values = c("Unadjusted (Welch)" = "#8C8C8C",
                                 "Adjusted (age + sex)" = "#1F4E9A")) +
  scale_shape_manual(values = c("Reject H0" = 16, "Fail to reject H0" = 21)) +
  labs(title = "Pairwise differences between group means",
       subtitle = "H0: difference = 0 | 95% CI corrected for 9 comparisons | decision: Holm-adjusted p < 0.05",
       x = "Difference in mean log2(biomarker / creatinine)", y = NULL,
       colour = NULL, shape = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"))
print(p_forest)
# ggsave("H0_pairwise_forest.png", p_forest, width = 11, height = 5, dpi = 300)


#### 5. ESPLORATIVO: l'effetto della diagnosi è lo stesso in uomini e donne? ####
# H0: nessuna interazione diagnosi x sesso (le differenze fra gruppi sono uguali in F e M).
models_int <- lapply(setNames(biomarkers, biomarkers), function(b)
  lm(reformulate(c("group * sex", "age"), response = paste0(b, "_Norm")), data = dat))

p_int <- sapply(biomarkers, function(b)
  lmtest::waldtest(models[[b]], models_int[[b]], test = "F",
                   vcov = function(x) sandwich::vcovHC(x, type = "HC3"))[2, "Pr(>F)"])
p_int_holm <- p.adjust(p_int, method = "holm")
data.frame(Biomarker = biomarkers, p_interaction = p_int, p_holm = p_int_holm)

# Medie stimate (a parità di età) per gruppo e sesso
means_sex <- do.call(rbind, lapply(biomarkers, function(b) {
  m <- models_int[[b]]
  e <- as.data.frame(emmeans::emmeans(m, c("group", "sex"),
                                      vcov. = sandwich::vcovHC(m, type = "HC3")))
  data.frame(Biomarker = b, group = e$group, sex = e$sex,
             mean = e$emmean / log(2), low = e$lower.CL / log(2), high = e$upper.CL / log(2))
}))

lab_int <- setNames(sprintf("%s\ninteraction p (Holm) = %.3f", biomarkers, p_int_holm), biomarkers)

p_sex <- ggplot(means_sex, aes(x = group, y = mean, colour = sex, group = sex)) +
  geom_line(position = position_dodge(width = 0.25)) +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0.15, position = position_dodge(width = 0.25)) +
  geom_point(size = 3, position = position_dodge(width = 0.25)) +
  facet_wrap(~ Biomarker, scales = "free_y", labeller = labeller(Biomarker = lab_int)) +
  scale_colour_manual(values = c("F" = "#E07A5F", "M" = "#2B5C8F"), labels = c("Women", "Men")) +
  labs(title = "Age-adjusted group means by sex", subtitle = "Points: estimated mean, bars: 95% CI",
       x = NULL, y = "log2(biomarker / creatinine)", colour = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"))
print(p_sex)
# ggsave("H0_sex_interaction.png", p_sex, width = 11, height = 4.5, dpi = 300)


#### 6. GRAFICO: dove entra l'età ####
# Punti = singoli pazienti; rette = previsioni dello STESSO modello dei punti blu
# (diagnosi + età + sesso). Le rette sono parallele perché il modello assume che
# l'effetto dell'età sia uguale nei tre gruppi: la distanza verticale fra due rette
# è la differenza aggiustata fra quei gruppi.
points_age <- do.call(rbind, lapply(biomarkers, function(b)
  data.frame(Biomarker = b, age = dat$age, group = dat$group,
             value = dat[[paste0(b, "_Norm")]] / log(2))))

lines_age <- do.call(rbind, lapply(biomarkers, function(b) {
  # ogni retta copre solo le età realmente osservate in quel gruppo
  grid <- do.call(rbind, lapply(levels(dat$group), function(g) {
    r <- range(dat$age[dat$group == g])
    expand.grid(group = g, age = seq(r[1], r[2]), sex = levels(dat$sex))
  }))
  grid$value <- predict(models[[b]], newdata = grid) / log(2)
  # media fra donne e uomini (stesso peso, come in emmeans)
  out <- aggregate(value ~ group + age, data = grid, FUN = mean)
  out$Biomarker <- b
  out
}))
lines_age$group <- factor(lines_age$group, levels = levels(dat$group))

p_age <- ggplot(points_age, aes(x = age, y = value, colour = group)) +
  geom_point(alpha = 0.3, size = 1.2) +
  geom_line(data = lines_age, linewidth = 1.3) +
  facet_wrap(~ Biomarker, scales = "free_y") +
  scale_colour_manual(values = c("Control" = "#2E9E5B", "Benign" = "#8E5BA6", "PDAC" = "#D7191C")) +
  labs(title = "Biomarker levels by age and diagnosis",
       subtitle = "Lines: linear model adjusted for age and sex (common age slope)",
       x = "Age (years)", y = "log2(biomarker / creatinine)", colour = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"))
print(p_age)
# ggsave("H0_age.png", p_age, width = 11, height = 4.8, dpi = 300)

# ALTERNATIVA alla sezione 6: boxplot per fascia d'età (richiede "dat" e "biomarkers" del blocco sopra)
# Stesse fasce di yasmin_script.R: fino a 60, 61-70, oltre 70 anni.
# È un grafico DESCRITTIVO: il test aggiustato per età resta quello del modello lineare.
# ALTERNATIVA alla sezione 6: boxplot per fascia d'età (richiede "dat" e "biomarkers" del blocco sopra)
# Stesse fasce di yasmin_script.R: fino a 60, 61-70, oltre 70 anni.
# È un grafico DESCRITTIVO: il test aggiustato per età resta quello del modello lineare.
age_long <- do.call(rbind, lapply(biomarkers, function(b)
  data.frame(Biomarker = b, group = dat$group,
             age_band = cut(dat$age, breaks = c(0, 60, 70, Inf),
                            labels = c("\u226460", "61-70", ">70")),
             value = dat[[paste0(b, "_Norm")]] / log(2))))

# Calcoliamo noi le 5 statistiche di ogni box (stessa regola di Tukey, 1.5 * IQR):
# così gli outlier non vengono disegnati e l'asse y si adatta ai soli baffi.
# I dati NON vengono modificati: mediane e quartili usano tutti i campioni.
box_stats <- do.call(rbind, lapply(
  split(age_long, list(age_long$Biomarker, age_long$group, age_long$age_band), drop = TRUE),
  function(d) {
    s <- boxplot.stats(d$value)$stats
    data.frame(Biomarker = d$Biomarker[1], group = d$group[1], age_band = d$age_band[1],
               ymin = s[1], lower = s[2], middle = s[3], upper = s[4], ymax = s[5])
  }))

p_age_box <- ggplot(box_stats, aes(x = age_band, fill = group)) +
  geom_boxplot(aes(ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax),
               stat = "identity", width = 0.7, position = position_dodge(0.8)) +
  facet_wrap(~ Biomarker, scales = "free_y") +
  scale_fill_manual(values = c("Control" = "#50C878", "Benign" = "#B284BE", "PDAC" = "#FE0000")) +
  labs(title = "Biomarker levels by age band and diagnosis",
       subtitle = "Outliers not shown",
       x = "Age (years)", y = "log2(biomarker / creatinine)", fill = NULL) +
  theme_bw(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), strip.text = element_text(face = "bold"))
print(p_age_box)
# ggsave("H0_age_boxplot.png", p_age_box, width = 11, height = 4.8, dpi = 300)
# ggsave("H0_age_boxplot.png", p_age_box, width = 11, height = 4.8, dpi = 300)
                                    

### other stuff ###

### LINEAR MODEL PER CIASCUN BIOMARCATORE  ###
#odello <- lm(log(Valore) ~ Diagnosi + Eta + Sesso, data = df)

### LINEAR MODEL MULTIVARIATE CASE (INCLUDE ALL THE THREE BIOMARKERS) ###
#Quando trasformi i biomarcatori con log(Biomarker), spesso la loro distribuzione diventa normale. In questo caso, lm() è esatto, più veloce e più semplice da interpretare.
#modello_multi <- lm(
#cbind(log(Biomarker1), log(Biomarker2), log(Biomarker3)) ~ Diagnosi + age + sex,
#data = df
#)

#### @claudio tenendo la diagnosi come response #SICCOME I NOSTRI TRE LIVELLI SONO ORDINATI SEGUENDO LA PROGESSIONE DI GRAVITA' DELLA MALATTIA

# 1. Imposta Diagnosi come fattore ORDINATO (dal livello più lieve al più grave)
#Impostando l'ordine esatto Control < Intermedio < Maligno, ogni Odds Ratio maggiore di 1 indicherà un aumento del rischio di progressione verso la malignità.
library(MASS)
install.packages("car")
library(car)
install.packages("brant")
library(brant)

# Nota: standardizzare i biomarcatori (scale) rende gli OR confrontabili tra loro!

clinical_model <- polr(
  diagnosis ~ scale(LYVE1_Norm) + scale(REG1B_Norm) + scale(TFF1_Norm) + age + sex,
  data = dataset,
  Hess = TRUE
)

# 3. Significatività di ogni predittore
#Anova(clinical_model, type = "III")

# 4. Odds Ratio (OR) per aumento di 1 Deviazione Standard di ciascun biomarcatore
OR_clinici <- exp(cbind(OR = coef(clinical_model), confint(clinical_model)))
print(round(OR_clinici, 3))
