- SCRIPTS IN LAVORAZIONE contiene tutti gli scripts con idee brainstormate, in diverse versioni... Se servono spunti o codici passati da ripescare :)
- Ho lasciato i tre scripts singoli di ciascuno di voi, con le modifiche apportate da ciascuno
- In DISCORSI E IDEE trovate il Google doc che vi mostravo in call, e il nostro doc what-to-say della work in progress presentation
- Debernardi et al 2020 data è il nostro dataset in csv

# FUTURE WORKS:
## YAS
Work on the **null hypothesis** on the mean of the groups (pairwise) → Produce something grafical to show (possibly, a plot).

  
Ha senso metterlo come risultato nella narrazione?
Si possono includere anche age e sex (quindi non guardare solo ai biomarkers)?
  
## CLA
Work on the **scatterplots** (tricky part) [prova cose]


- Prova plot differenti:


        - pairs x matrice (un diagnostic group at a time)


        oppure


        - esiste un grafico con 3 assi (3D) che su ogni asse ha un biomarker? (sempre 1 diagnostic group at a time)


        ? traccio la linea di linear regression

        
In più...


        - posso includere anche age e sex così poi andiamo a vedere la correlazione con la diagnosi?

        
        - esiste qualcosa per vedere correlazione overall nei tre gruppi?
        

## GAB


- **Clean the dataset** from outliers (from the boxplot, trovi già il codice per filtrare out gli outliers nel mio script "sistemando.R")

  
- Metti nella cartella plot il grafico dei **boxplots** con outliers e fold change (controlla come hai calcolato fold change prima)

  
- Sistema la **heatmap**: prova a farne una per la correlazione tra biomarcatori, e una per sex e age contro diagnosi, per provare a vedere correlazione (vedi se si può fare un unicum)

## SER
- Two models of **glm** (logistic regression)

  
- performare **Diagnostica** per vedere com'è, vedo tipo se sex e age o se un biomarker non è significativo

  
- Create PLOT folder, and insert the plots produced for the presentation of the dataset

  
- Rifittare **histograms** sui dati cleaned prodotti da Gabriels (nel caso ce li chiedano)

