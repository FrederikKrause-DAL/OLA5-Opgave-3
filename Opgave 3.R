library(tidyverse)


# Opgave 3.1 --------------------------------------------------------------
# Henter fil fra vinduet
skema <- read_csv2("regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv",
                      locale = locale(encoding = "latin1"))


dim(skema)   

# 2. Giv første kolonne et kort navn
skema <- skema |> rename(svar = 1)
table(skema$svar) #Kan se der står Dårlig og dårlige men burde måle det samme men står seperat?

    #.1 laver nyt skema med 3 kategorier i stedet
    skema$svar3 <- as.character(skema$svar)

# 3. Ved lige at se i datasættet kan de ses at "Dårlig" og "Dårlige" står der og er det samme svar men stavet på to måder, så slår dem sammen
skema$svar[skema$svar == "Dårlig"] <- "Dårlige"
table(skema$svar)

     #.1 Samler meget dårlige/dårlige til en kategori og samme med meget gode/gode og fjerner "ved ikke"
     skema$svar3[skema$svar3 == "Meget dårlige"] <- "Dårlig"
     skema$svar3[skema$svar3 == "Dårlige"]       <- "Dårlig"
     skema$svar3[skema$svar3 == "Gode"]          <- "God"
     skema$svar3[skema$svar3 == "Meget gode"]    <- "God"
     skema$svar3[skema$svar3 == "Ved ikke"] <- NA

# 4. Sæt svarene i den rigtige rækkefølge
skema$svar <- factor(skema$svar,
                     levels = c("Meget dårlige", "Dårlige", "Neutrale",
                                "Gode", "Meget gode", "Ved ikke"))
table(skema$svar)

     #.1 Rækkefølge for de tre kategorier
    skema$svar3 <- factor(skema$svar3,
                      levels = c("Dårlig", "Neutrale", "God"))

# 5. Tæl svarene og beregn procent (base R)
antal   <- table(skema$svar)
procent <- round(antal / sum(antal) * 100, 1)

antal
procent

       #.1 beregner procent for de 3 kategorier
       antal3   <- table(skema$svar3)
       procent3 <- round(antal3 / sum(antal3) * 100, 1)
       procent3
       
# 6. Søjlediagram
barplot(procent)
fordeling <- as.data.frame(procent)

ggplot(fordeling, aes(x = Var1, y = Freq, fill = Var1)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = paste0(Freq, " %")), vjust = -0.5) +
  scale_fill_manual(values = c("Meget dårlige" = "#D0603A", "Dårlige"  = "#D0603A",
                               "Neutrale"      = "#B3B3B3", "Gode"     = "#1F5FA8",
                               "Meget gode"    = "#1F5FA8", "Ved ikke" = "#B3B3B3")) +
  labs(title    = "71 % af virksomhederne ser gode eller meget gode muligheder for at låne penge",
       subtitle = "Hvordan ser du mulighederne for at låne penge til din virksomhed?",
       x        = "Svar",
       y        = "Andel af virksomhederne (%)",
       caption  = "Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv (fiktivt spørgsmål).\nBlå = positive svar, orange = negative svar, grå = neutrale og ved ikke.") +
  theme_minimal()

        #.1
        barplot(procent3)
        fordeling3 <- as.data.frame(procent3)
        ggplot(fordeling3, aes(x = Var1, y = Freq, fill = Var1)) +
          geom_col(width = 0.6, show.legend = FALSE) +
          geom_text(aes(label = paste0(Freq, " %")), vjust = -0.5) +
          scale_fill_manual(values = c("Dårlig" = "#D0603A",
                                       "Neutrale"              = "#B3B3B3",
                                       "God"       = "#1F5FA8")) +
          labs(title    = "72 % af virksomhederne ser gode muligheder for at låne penge",
               subtitle = "Hvordan ser du mulighederne for at låne penge til din virksomhed? (\"Ved ikke\" er udeladt)",
               x        = "Svar",
               y        = "Andel af virksomhederne (%)",
               caption  = "Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv (fiktivt spørgsmål).") +
          theme_minimal()

# Opgave 3.2 --------------------------------------------------------------
library(ordinal)
 
                            
      # prepping og rensning af data -------------
        
        
      # Vil gerne have de nyeste tal, men kan se i datasættet at ikke mange er fyldt ud, så tester hvor mange procent der er fyldt ud de sidste 2 år i datasættet
        mean(!is.na(skema$`Balance 2021 (1.000 kr)`)) * 100
        mean(!is.na(skema$`Balance 2020 (1.000 kr)`)) * 100
        #Ud fra den stærkeste variabel i artiklerne, er det 2020 tal vi skal fortsætte med
        
      # Lav et lille datasæt med korte navne. Vi bruger svar3 (3 kategorier, som DI)
      model_data <- data.frame(
        svar        = skema$svar3,
        balance     = skema$`Balance 2020 (1.000 kr)`,
        afkast      = skema$`Afkastningsgrad 2020 (%)`,
        soliditet   = skema$`Soliditetsgrad 2020 (%)`,
        likviditet  = skema$`Likviditetsgrad 2020 (%)`,
        ansatte     = skema$`Antal ansatte Cvr-nr.`
      )
      
      # "Ved ikke" er allerede NA i svar3, så de fjernes ved at fjerne NA i svar
      model_data <- subset(model_data, !is.na(svar))
      nrow(model_data)
      
      # Antal NA i hver kolonne
      colSums(is.na(model_data))
      
      # Antal rækker med mindst én NA og hvilke virksomheder det er
      sum(!complete.cases(model_data))
      model_data[!complete.cases(model_data), ]
      
      # Fjerner virksomheder uden regnskabstal for 2020
      model_data <- subset(model_data, complete.cases(model_data))
      sum(!complete.cases(model_data))   # skal være 0
      nrow(model_data)
      levels(model_data$svar)            # skal være Dårlig, Neutrale, God
      
      
      # Balancen er meget skæv (få meget store virksomheder), så vi bruger også log som DI
      model_data$log_balance <- log(model_data$balance)
      
      # Likviditetsgraden måles i 100 procentpoint, så clm ikke giver advarslen
      model_data$likviditet100 <- model_data$likviditet / 100
                    
                    
                    # Opgave 3.2 – Beskrivende statistik -----
                    # Størrelsesgrupper efter antal ansatte (som i DI's første figur)
                    model_data$ansatte_gruppe <- cut(model_data$ansatte,
                                                     breaks = c(-Inf, 20, 50, 100, Inf),
                                                     labels = c("5-20", "21-50", "51-100", "Over 100"))
                    table(model_data$ansatte_gruppe)
                    
                    # Faste farver og dansk talformat til figurerne
                    farver3 <- c("Dårlig" = "#D0603A", "Neutrale" = "#B3B3B3", "God" = "#1F5FA8")
                    dk      <- function(x, acc = 0.1) scales::number(x, accuracy = acc, decimal.mark = ",", big.mark = ".")
                    kilde   <- "Kilde: regnskaber_industri_transport_byg_5_25000_ansatte_anonym.csv, regnskabsåret 2020 (fiktivt spørgsmål)."
                    
                    variabler <- c("afkast", "soliditet", "likviditet", "balance", "log_balance", "ansatte")
                    
                    # 1. Samlet beskrivende statistik for alle virksomheder
                    beskriv <- function(x) {
                      c(n = length(x), gns = mean(x), median = median(x), sd = sd(x), min = min(x), maks = max(x))
                    }
                    samlet <- t(sapply(model_data[variabler], beskriv))
                    round(samlet, 2)
                    
                    # 2. Gennemsnit og median pr. svargruppe
                    gns_gruppe    <- aggregate(model_data[variabler], by = list(svar = model_data$svar), FUN = mean)
                    median_gruppe <- aggregate(model_data[variabler], by = list(svar = model_data$svar), FUN = median)
                    gns_gruppe
                    median_gruppe
                    
                    # Langt format (én række pr. svargruppe og variabel) – bruges i figurerne
                    gns_lang <- gns_gruppe |>
                      pivot_longer(-svar, names_to = "variabel", values_to = "gns")
                    
                    navne <- c(afkast = "Afkastningsgrad (%)", soliditet = "Soliditetsgrad (%)",
                               likviditet = "Likviditetsgrad (%)", balance = "Balance (1.000 kr.)",
                               log_balance = "Log(balance)", ansatte = "Antal ansatte")
                    gns_lang$navn <- factor(navne[gns_lang$variabel], levels = navne)
                    
                    # Hjælper til titlerne: gennemsnit for én variabel i én gruppe
                    gns_af <- function(var, grp) gns_gruppe[gns_gruppe$svar == grp, var]
                    
                    # 3. Figur 1: Svarfordeling efter antal ansatte (som DI's første figur)
                    fig1_data <- as.data.frame(prop.table(table(model_data$ansatte_gruppe, model_data$svar), margin = 1) * 100)
                    names(fig1_data) <- c("ansatte_gruppe", "svar", "andel")
                    
                    god_lille <- fig1_data$andel[fig1_data$ansatte_gruppe == "5-20"     & fig1_data$svar == "God"]
                    god_stor  <- fig1_data$andel[fig1_data$ansatte_gruppe == "Over 100" & fig1_data$svar == "God"]
                    
                    ggplot(fig1_data, aes(x = ansatte_gruppe, y = andel, fill = svar)) +
                      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
                      geom_text(aes(label = dk(andel)), position = position_dodge(width = 0.8), vjust = -0.4, size = 3.2) +
                      scale_fill_manual(values = farver3) +
                      labs(title    = paste0(dk(god_stor), " % af virksomhederne med over 100 ansatte ser gode lånemuligheder, mod ",
                                             dk(god_lille), " % blandt dem med 5-20 ansatte"),
                           subtitle = "Fordeling af svarene inden for hver størrelsesgruppe (summer til 100 % pr. gruppe)",
                           x        = "Antal ansatte",
                           y        = "Andel af virksomhederne (%)",
                           fill     = NULL,
                           caption  = paste0(kilde, "\n", nrow(model_data), " virksomheder. \"Ved ikke\" er udeladt.")) +
                      theme_minimal() +
                      theme(legend.position = "top", plot.title = element_text(face = "bold"))
                    
                    # 4. Figur 2: Gennemsnitlige nøgletal pr. svargruppe (som DI's anden figur)
                    ggplot(subset(gns_lang, variabel %in% c("afkast", "soliditet", "likviditet")),
                           aes(x = svar, y = gns, fill = svar)) +
                      geom_col(width = 0.7, show.legend = FALSE) +
                      geom_text(aes(label = dk(gns)), vjust = -0.4, size = 3.4) +
                      facet_wrap(~ navn, scales = "free_y") +
                      scale_fill_manual(values = farver3) +
                      labs(title    = paste0("Virksomheder med gode lånemuligheder har en soliditetsgrad på ",
                                             dk(gns_af("soliditet", "God")), " % mod ",
                                             dk(gns_af("soliditet", "Dårlig")), " % blandt dem med dårlige"),
                           subtitle = "Gennemsnitlig afkastnings-, soliditets- og likviditetsgrad efter svargruppe, 2020",
                           x        = NULL,
                           y        = "Gennemsnit (%)",
                           caption  = paste0(kilde, "\nSimple gennemsnit, ikke renset for ekstreme værdier. Panelerne har forskellige y-akser.")) +
                      theme_minimal() +
                      theme(legend.position = "top", legend.text   = element_text(size = 13),  plot.title  = element_text(face = "bold", size = 18),
                            plot.subtitle = element_text(size = 13)) 
                    
                    # 5. Figur 3: Størrelse pr. svargruppe – log(balance) og antal ansatte (som DI's tredje figur)
                    ggplot(subset(gns_lang, variabel %in% c("log_balance", "ansatte")),
                           aes(x = svar, y = gns, fill = svar)) +
                      geom_col(width = 0.7, show.legend = FALSE) +
                      geom_text(aes(label = dk(gns)), vjust = -0.4, size = 3.4) +
                      facet_wrap(~ navn, scales = "free_y") +
                      scale_fill_manual(values = farver3) +
                      labs(title    = paste0("Virksomheder med gode lånemuligheder er større: i gennemsnit ",
                                             dk(gns_af("ansatte", "God"), 1), " ansatte mod ",
                                             dk(gns_af("ansatte", "Dårlig"), 1), " blandt dem med dårlige"),
                           subtitle = "Gennemsnitlig log(balance) og antal ansatte efter svargruppe, 2020",
                           x        = NULL,
                           y        = "Gennemsnit",
                           caption  = paste0(kilde, "\nBalancen (1.000 kr.) er taget med den naturlige logaritme, fordi den er meget skævt fordelt. Panelerne har forskellige y-akser.")) +
                      theme_minimal() +
                      theme(legend.position = "top", legend.text   = element_text(size = 13),  plot.title  = element_text(face = "bold", size = 18),
                            plot.subtitle = element_text(size = 13))                    
        


# Brug er CLM modellen ----------------------------------------------------
    
    # Model (1): den generelle model med alle udvalgte variabler
    fm_komplet <- clm(svar ~ log(balance) + likviditet100 + afkast + soliditet, data = model_data)
    summary(fm_komplet)
    
    # Får kun log(balance) for at være signifikant
    
    # Laver modellen med forskellige kombinationer
                                  # Sagde ikke noget nyt    
                                  fm_forsøg1 <- clm(svar ~ log(balance) + likviditet100, data = model_data)
                                  summary(fm_forsøg1) # Kun balancen er signifikant
                                  
                                  fm_forsøg2 <- clm(svar ~ log(balance) + soliditet, data = model_data)
                                  summary(fm_forsøg2) # Kun balancen er signifikant
                                  
                                  fm_forsøg3 <- clm(svar ~ log(balance) + afkast, data = model_data)
                                  summary(fm_forsøg3) # Kun balancen er signifikant
                                  
    # Soliditet er på egen hånd mest signifikant
    fm_forsøg4 <- clm(svar ~ likviditet100 + afkast + soliditet, data = model_data)
    summary(fm_forsøg4) # afkast og soliditet er lige signifikant, og likviditet er lidt mindre signifikant
    
    fm_forsøg5 <- clm(svar ~ soliditet, data = model_data)
    summary(fm_forsøg5) # soliditet er stadig meget signifikant
    
    fm_forsøg6 <- clm(svar ~ afkast, data = model_data)
    summary(fm_forsøg6) # afkast alene er blevet mindre signifikant
    
    fm_forsøg7 <- clm(svar ~ likviditet100, data = model_data)
    summary(fm_forsøg7) # likviditet alene er insignifikant
    
    # Variablerne balance og soliditet er mest signifikante isoleret, men sammen er det kun balancen som er.
    # Undersøger hvordan korrelationen er mellem de to variabler og hvordan det kan forklare, at soliditeten mister sin betydning, når balancen tages med i modellen. 
    cor(model_data$log_balance, model_data$soliditet) # Lav på 0,117
    
    # Datasæt for hver svargruppe
    daarlig  <- subset(model_data, svar == "Dårlig")
    neutrale <- subset(model_data, svar == "Neutrale")
    god      <- subset(model_data, svar == "God")
    
    # Korrelation mellem log(balance) og soliditet i hver gruppe
    cor_grupper <- c(
      Dårlig   = cor(daarlig$log_balance,  daarlig$soliditet),
      Neutrale = cor(neutrale$log_balance, neutrale$soliditet),
      God      = cor(god$log_balance,      god$soliditet)
    )
    cor_grupper # Kan ses at det er 
    
    # Model (2): kun de variabler, der var signifikante på 5 %-niveau i model (1) (som DI's model 2)
    fm_simpel <- clm(svar ~ log(balance), data = model_data)
    summary(fm_simpel)

    
    # Sandsynlighed (odds omregnet til sandsynlighed) for hvert svar ved forskellige balancer (1.000 kr.) – lettere at formidle, som DI gør
    2^coef(fm_simpel)["log(balance)"] # odds
    
    eksempel <- data.frame(balance = c(1000, 2800, 10000, 20000))
    ssh <- predict(fm_simpel, newdata = eksempel, type = "prob")$fit
    round(cbind(eksempel, ssh * 100), 1)

    # Som i artiklen: sandsynligheden for hvert svar for hver virksomhed i datasættet
    # (svar fjernes fra newdata, ligesom rating fjernes i artiklen)
    pred <- predict(fm_simpel, newdata = subset(model_data, select = -svar))$fit
    head(cbind(model_data[c("balance", "svar")], round(pred, 3)))
    predDF <- as.data.frame(cbind(model_data[c("balance", "svar")], round(pred, 3)))
    
    ##Visualisering----
    # Figur: Sandsynlighed for hvert svar efter balance (fra fm_simpel)
  
    # 1. Række af balancer fra lille til stor (1 %- til 99 %-fraktilen)
    graense <- quantile(model_data$balance, c(0.01, 0.99))
    nyt <- data.frame(balance = exp(seq(log(graense[1]), log(graense[2]), length.out = 200)))
    
    # 2. Modellens sandsynligheder for hvert svar ved hver balance
    ssh <- predict(fm_simpel, newdata = nyt, type = "prob")$fit
    
    # 3. Langt format til ggplot
    kurver <- data.frame(balance = nyt$balance, ssh, check.names = FALSE) |>
      pivot_longer(-balance, names_to = "svar", values_to = "sandsynlighed")
    kurver$svar <- factor(kurver$svar, levels = c("Dårlig", "Neutrale", "God"))
    
    # 4. Vendepunktet: midt mellem de to tærskler (Dårlig = God, og Neutrale topper)
    b    <- coef(fm_simpel)["log(balance)"]
    midt <- exp(mean(fm_simpel$Theta) / b) / 1000   # i mio. kr.
    midt
    
    # Punkt 1: hvor Neutrale krydser Dårlig (fortegnsskift)
    forskel1 <- ssh[, "Neutrale"] - ssh[, "Dårlig"]
    punkt1   <- which(diff(sign(forskel1)) != 0)[1]
    nyt$balance[punkt1] / 1000
    round(ssh[punkt1, ] * 100, 1)
    
    # Punkt 2: hvor Neutrale krydser God (fortegnsskift)
    forskel2 <- ssh[, "Neutrale"] - ssh[, "God"]
    punkt2   <- which(diff(sign(forskel2)) != 0)[1]
    nyt$balance[punkt2] / 1000
    round(ssh[punkt2, ] * 100, 1)
    
    
    # 5. Figur
    ggplot(kurver, aes(x = balance / 1000, y = sandsynlighed * 100, colour = svar)) +
      geom_line(linewidth = 1.2) +
      geom_vline(xintercept = midt, linetype = "dashed", colour = "grey40") +
      annotate("text", x = midt, y = 95, hjust = -0.05, size = 4.5,
               label = paste0("Vendepunkt: ", dk(midt), " mio. kr.\nDårlig og God lige sandsynlige")) +
      scale_colour_manual(values = farver3) +
      scale_x_log10(labels = scales::label_number(decimal.mark = ",", big.mark = ".")) +
      labs(title    = paste0("Over ", dk(midt), " mio. kr. i balance hælder virksomhederne mod gode lånemuligheder"),
           subtitle = "Forudsagt sandsynlighed for hvert svar efter virksomhedens balance (cumulative link model)",
           x        = "Balance (mio. kr., logaritmisk akse)",
           y        = "Sandsynlighed (%)",
           colour   = NULL,
           caption  = paste0(kilde, "\nModel: svar ~ log(balance). Kurverne summer til 100 % ved hver balance. Den stiplede linje markerer midtpunktet mellem de to tærskler.
                              
                              Ved en balance på ca. 2,8 mio. kr. er sandsynligheden for 'Dårlig' og 'God' lige stor (ca. 30 %), og sandsynligheden 
                             for 'Neutrale' er højest (ca. 39 %). Det er midtpunktet mellem de to tærskler. Under denne balance hælder 
                             virksomhederne mod en negativ vurdering af lånemulighederne og over mod en positiv.")) +
      theme_minimal() +
      theme(legend.position = "top", legend.text   = element_text(size = 13),  plot.title  = element_text(face = "bold", size = 18),
            plot.subtitle = element_text(size = 13))
    