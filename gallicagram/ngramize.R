extract_mot = function(mot){
  table<-unnest_tokens(as.data.frame(mot),ngram,mot, token = "ngrams", n = 1)
  nb<-length(table$ngram)
  return(paste(table$ngram,collapse=" "))
}

ngramize<-function(input,nouvrequette,gallicagram,agregator){
  library(glue)
  show_spinner(spin_id="ngram")
  from<-input$beginning
  to<-input$end
  resolution <- recode(input$resolution, "Année"="annee","Mois"="mois")
  url_base = api_base #Défini dans server.R (GALLICAGRAM_API)
  if(input$doc_type==30 & input$cooccurrences){
    mots = str_split(input$mot,"&")[[1]]
    for(mot_cooccur in mots){
      if(str_detect(mot_cooccur,"\\*")){
        resolution = recode(input$resolution,"Mois"="mois","Année"="annee")
        mot1 = str_split(mot_cooccur,"\\*")[[1]][1] %>% tolower()
        mot2 = str_split(mot_cooccur,"\\*")[[1]][2] %>% tolower()
        if(input$scale_cooccur==1){df = read.csv(glue("{url_base}/cooccur?mot1={mot1}&mot2={mot2}&from={from}&to={to}&resolution={resolution}"))
        df = dplyr::rename(df,count=n,base = total)
        }else{df = read.csv(glue("{url_base}/contain?mot1={mot1}&mot2={mot2}&from={from}&to={to}&resolution={resolution}"))
        df = dplyr::rename(df,count=n,base=total)
        }
      }
      df$mot = mot_cooccur
      if(mot_cooccur==mots[1]){tableau = df
      }else{tableau = rbind(tableau,df)}
    }
    tableau$url = "https://www.lemonde.fr/"
    tableau$corpus="Presse"
    tableau$langue="Français"
    tableau$bibli="Le Monde"
  }
  
  ##Persée
  if(input$doc_type == 34){
    mots = str_split(input$mot,"&")[[1]]
    for(mots1 in mots){
      mots2 = str_split(mots1,"[+]")[[1]]
      for(mot in mots2){
        mot = extract_mot(mot)
        df = read.csv(glue("{url_base}/query_persee?mot={URLencode(mot)}&from={from}&to={to}&by_revue={str_to_title(tolower(input$persee_by_revue))}&revue=",paste(input$rev_persee,collapse="+")))
        df = dplyr::rename(df,count=n,base = total,mot=gram)
        print(df)
        if(mot == extract_mot(mots2[1])){df_long=df
        }else{df_long = rbind(df_long,df)}
      }
      if(input$persee_by_revue){
        df_sum = df_long %>% dplyr::group_by(annee,revue) %>% dplyr::summarise(count=sum(count),base = mean(base),revue=unique(revue))
        }else{df_sum = df_long %>% dplyr::group_by(annee) %>% dplyr::summarise(count=sum(count),base = mean(base))}
      df_sum$mot = mots1
      if(mots1==mots[1]){tableau = df_sum
      }else{tableau = rbind(tableau,df_sum)}
    }
    tableau$url =str_c("https://www.persee.fr/search?l=fre&da=",tableau$annee,"&q=",tableau$mot)
    if(length(input$rev_persee) < 362){tableau$url = str_c(tableau$url,paste(str_c("&c=",input$rev_persee),collapse=""))}
    #!identical(input$rev_persee,"all")
    tableau$corpus="Presse"
    tableau$langue="Français"
    tableau$bibli="Persée"
  }
  if(input$doc_type == 30){##LeMonde_rubriques
    mots = str_split(input$mot,"&")[[1]]
    for(mots1 in mots){
      mots2 = str_split(mots1,"[+]")[[1]]
      for(mot in mots2){
        mot = extract_mot(mot)
        df = read.csv(glue("{url_base}/query?corpus=lemonde_rubriques&mot={URLencode(mot)}&from={from}&to={to}&rubrique={paste(input$rubrique_lemonde,collapse='+')}&by_rubrique={str_to_title(tolower(input$lemonde_by_rubrique))}&resolution={resolution}"))
        df = dplyr::rename(df,count=n,base = total,mot=gram)
        print(df)
        if(mot == extract_mot(mots2[1])){df_long=df
        }else{df_long = rbind(df_long,df)}
      }
      if(input$lemonde_by_rubrique){
        df_sum = df_long %>% dplyr::group_by_at(vars(intersect(c("annee","mois","rubrique"), names(df_long)))) %>%
           dplyr::summarise(count=sum(count),base = mean(base),rubrique=unique(rubrique)) %>% ungroup()
      }else{
        group_cols <- c("annee", if ("mois" %in% colnames(df_long)) "mois" else NULL)
        df_sum = df_long %>% dplyr::group_by(across(all_of(group_cols))) %>% dplyr::summarise(count=sum(count),base = mean(base))  %>% ungroup()}
      df_sum$mot = mots1
      if(mots1==mots[1]){tableau = df_sum
      }else{tableau = rbind(tableau,df_sum)}
    }
    tableau$url =str_c("https://www.lemonde.fr/recherche/?search_keywords=%22",tableau$mot,"%22&start_at=01%2F01%2F",tableau$annee,"&end_at=31%2F12%2F",tableau$annee)
    #!identical(input$rev_persee,"all")
    if("mois" %in% colnames(tableau)){
      z = tableau$mois < 10
      tableau$mois[z] = str_c("0",tableau$mois[z])
    }
    tableau$corpus="Le Monde"
    tableau$langue="Français"
    tableau$bibli="Le Monde"
  }
  if(input$doc_type %in% c(81,82)){
    mots = str_split(input$mot,"&")[[1]]
    for(mots1 in mots){
      mots2 = str_split(mots1,"[+]")[[1]]
      for(mot in mots2){
        mot = extract_mot(mot)
        corpus = recode(input$doc_type,`81`="rap",`82`="prenoms")
        df = read.csv(glue("{url_base}/query?corpus={corpus}&mot={URLencode(mot)}&from={from}&to={to}"))
        df = dplyr::rename(df,count=n,base = total,mot=gram)
        print(df)
        if(mot == extract_mot(mots2[1])){df_long=df
        }else{df_long = rbind(df_long,df)}
      }
     df_sum = df_long %>% dplyr::group_by(annee) %>% dplyr::summarise(count=sum(count),base = mean(base))
      df_sum$mot = mots1
      if(mots1==mots[1]){tableau = df_sum
      }else{tableau = rbind(tableau,df_sum)}
    }
    mot_url = str_replace_all(tableau$mot," ","%20")
    mot_url = str_replace_all(mot_url,"\\+","\\|")
    tableau$url =str_c("https://shiny.ens-paris-saclay.fr/guni/source_rap?mot=",mot_url,"&year=",tableau$annee)
    #!identical(input$rev_persee,"all")
    tableau$corpus="Rap"
    tableau$langue="Français"
    tableau$bibli="Genius"
  }
  if(input$doc_type %in% c(30,34,81,82)){
    if(input$resolution=="Mois"){tableau$date = paste(tableau$annee,tableau$mois,sep="/")
    tableau = select(tableau,-annee,-mois)}
    if(input$resolution=="Année"){tableau$date = tableau$annee}
    tableau$search_mode<-"N-gramme"
    print(tableau)
    tableau$ratio = tableau$count/tableau$base
    data = list(tableau,paste(input$mot,collapse="&"),input$resolution)
    names(data) = c("tableau","mot","resolution")
    hide_spinner(spin_id="ngram")
    return(data)
  }
  
  if(gallicagram==1 & to>1950){to=1950}
  if(gallicagram==1 & from<1789){from=1789}
  if(gallicagram==2 & to>2022){to=2022}
  if(gallicagram==2 & from<1945){from=1945}
  
  if(input$resolution=="Semaine"){
    from=min(input$dateRange)
    to<-max(input$dateRange)
    to<-str_replace_all(to,"-","/")
    from<-str_replace_all(from,"-","/")
  }
  
  
  if(input$joker==F){mots = str_split(input$mot,"&")[[1]]}
  if(input$joker==T){mots = str_split(nouvrequette,"&")[[1]]}
  
  increment<-1
  
  # Corpus de l'API correspondant au doc_type (doc_type 0 : presse Gallica puis Le Monde ; 56 : presse puis livres)
  corpus = recode(as.character(input$doc_type),`1`="presse",`2`="livres",`43`="ddb",`66`="figaro",`67`="huma",
                  `68`="constitutionnel",`69`="paris",`70`="moniteur",`71`="temps",`72`="petit_journal",
                  `73`="petit_parisien",`74`="journal_officiel",`75`="journal_des_debats",`76`="la_presse",
                  `77`="subtitles",`78`="subtitles_en",`99`="american_stories")
  if(gallicagram==1 | agregator==1){corpus="presse"}
  if(gallicagram==2){corpus="lemonde"}
  if(agregator==2){corpus="livres"}
  api_resolution = recode(input$resolution,"Année"="annee","Mois"="mois","Semaine"="jour")
  
  # Toutes les dates de la période, y compris celles sans données (base NA)
  if(input$resolution=="Année"){dates = from:to}
  if(input$resolution=="Mois"){dates = paste0(rep(from:to,each=12),"/",sprintf("%02d",1:12))}
  if(input$resolution=="Semaine"){dates = format(seq(as.Date(from),as.Date(to),by="day"),"%Y/%m/%d")}
  
  for(mot1 in mots){
    
    mots2 = str_split(mot1,"[+]")[[1]]
    voyelles = grep("^[aeiouéh]",mots2)
    if(length(voyelles)>0){mots2=append(mots2,str_c("l'",mots2[voyelles]))}
    mots2 = unique(sapply(mots2,extract_mot,USE.NAMES=FALSE))
    print(mots2)
    # Une requête par variante ('+') : les variantes peuvent avoir des longueurs différentes
    w = list(data.frame(date=dates[0],count=numeric(0),base=numeric(0)))
    for(mot in mots2){
      df = api_csv("query_ngram",list(corpus=corpus,mot=mot,from=str_remove_all(from,"/"),to=str_remove_all(to,"/"),
                                      resolution=api_resolution))
      if(is.null(df) || nrow(df)==0){next}
      if(input$resolution=="Année"){df$date = df$annee}
      if(input$resolution=="Mois"){df$date = str_c(df$annee,"/",sprintf("%02d",df$mois))}
      if(input$resolution=="Semaine"){df$date = str_c(df$annee,"/",sprintf("%02d",df$mois),"/",sprintf("%02d",df$jour))}
      w[[length(w)+1]] = data.frame(date=df$date,count=df$n,base=as.numeric(df$total))
    }
    # Les variantes s'additionnent (comptes et fréquences) ; la base est celle de la première variante
    w = bind_rows(w) %>% mutate(ratio=count/base) %>% group_by(date) %>%
      summarise(count=sum(count),base=first(base),ratio=sum(ratio))
    z = left_join(data.frame(date=dates),w,by="date")
    z$count[is.na(z$count)]<-0
    if(input$resolution=="Semaine"){
      z$date<-as.Date(z$date)
      z<-z%>%
        summarise_by_time(
          .date_var = date,
          .by       = "week",
          count  = sum(count),
          base=sum(base,na.rm=TRUE) #Jours sans parution ignorés
        )
      z$date<-str_replace_all(z$date,"-","/")
      z$ratio=z$count/z$base
    }
    z$mot<-mot1
    mot2<-mot1
    or<-""
    or_end<-""
    if(str_detect(mot2,"[+]")){
      mots_or = str_split(mot2,"[+]")[[1]]
      or1<-NA
      or1_end<-NA
      for (j in 2:length(mots_or)) {
        
        or1[j]<-str_c("or%20text%20adj%20%22",mots_or[j],"%22%20")
        or1_end[j]<-str_c("%20",mots_or[j])
        or<-str_c(or,or1[j])
        or_end<-str_c(or_end,or1_end[j])
      }
      mot1<-mots_or[1]} else{mot1=mot2}
    if(input$doc_type==2){
      z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22monographie%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"%22%20and%20gallicapublication_date%3C=%22",z$date,"%22)&suggest=10&keywords=",mot1,or_end)
    }
    if(input$doc_type==56){
      z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22monographie%22%20or%20dc.type%20all%20%22fascicule%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"%22%20and%20gallicapublication_date%3C=%22",z$date,"%22)&suggest=10&keywords=",mot1,or_end)
    }
    if( (input$doc_type==1 | gallicagram==1) & input$resolution=="Année"){
      z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22fascicule%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"%22%20and%20gallicapublication_date%3C=%22",z$date,"%22)&suggest=10&keywords=",mot1,or_end)
    }
    if((input$doc_type==1 | gallicagram==1) & input$resolution=="Mois"){
      z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22fascicule%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"/01%22%20and%20gallicapublication_date%3C=%22",z$date,"/31%22)&suggest=10&keywords=",mot1,or_end)
    }
    if((input$doc_type==30 | gallicagram==2) & input$resolution=="Année"){
      z$url<-str_c("https://www.lemonde.fr/recherche/?search_keywords=%22",mot1,"%22&start_at=01%2F01%2F",z$date,"&end_at=31%2F12%2F",z$date,"&search_sort=relevance_desc")
    }
    if((input$doc_type==30 | gallicagram==2) & input$resolution=="Mois"){
      z$url<-str_c("https://www.lemonde.fr/recherche/?search_keywords=%22",mot1,"%22&start_at=01%2F",str_extract(z$date,"..$"),"%2F",str_extract(z$date,"...."),"&end_at=31%2F",str_extract(z$date,"..$"),"%2F",str_extract(z$date,"...."),"&search_sort=relevance_desc")
      #z<-z[z$date<="2022/08",]
    }
    if(input$doc_type==30 & input$resolution=="Semaine"){
      z$url<-str_c("https://www.lemonde.fr/recherche/?search_keywords=%22",mot1,"%22&start_at=",substr(z$date,9,10),"%2F",substr(z$date,6,7),"%2F",str_extract(z$date,"...."),"&end_at=",substr(z$date,9,10),"%2F",substr(z$date,6,7),"%2F",str_extract(z$date,"...."),"&search_sort=relevance_desc")
      #z<-z[z$date<="2022/08/31",]
    }
    if(input$doc_type==43 & input$resolution=="Année"){
      z$url = str_c("https://www.deutsche-digitale-bibliothek.de/search/newspaper?query=%22",mot1,"%22&language=ger&fromDay=1&fromMonth=1","&fromYear=",z$date,"&toDay=31&toMonth=12&toYear=",z$date)
    }
    if(input$doc_type==43 & input$resolution=="Mois"){
      end_of_month = c(31,28,31,30,31,30,31,31,30,31,30,31)
      mois = as.integer(str_extract(z$date,"..$"))
      z$url = str_c("https://www.deutsche-digitale-bibliothek.de/search/newspaper?query=%22",mot1,"%22&language=ger&fromDay=1&fromMonth=",mois,"&fromYear=",str_extract(z$date,"...."),"&toDay=",end_of_month[mois],"&toMonth=",mois,"&toYear=",str_extract(z$date,"...."))
    }
    if(input$doc_type %in% 66:76){
      codes = c("cb34355551z","cb327877302","cb32747578p","cb327986698","cb34452336z","cb34431794k","cb32895690j","cb34419111x","cb34378481r","cb39294634r","cb34448033b")
      names(codes) = as.character(66:76)
      if(input$resolution=="Année"){z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22fascicule%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"%22%20and%20gallicapublication_date%3C=%22",z$date,"%22%20and%20arkPress%20adj",codes[as.character(input$doc_type)],"_date)&suggest=10&keywords=",mot1,or_end)}
      if(input$resolution=="Mois"){z$url<-str_c("https://gallica.bnf.fr/services/engine/search/sru?operation=searchRetrieve&exactSearch=true&maximumRecords=20&startRecord=0&collapsing=false&version=1.2&query=(dc.language%20all%20%22fre%22)%20and%20(text%20adj%20%22",mot1,"%22%20",or,")%20%20and%20(dc.type%20all%20%22fascicule%22)%20and%20(ocr.quality%20all%20%22Texte%20disponible%22)%20and%20(gallicapublication_date%3E=%22",z$date,"/01%22%20and%20gallicapublication_date%3C=%22",z$date,"/31%22%20and%20arkPress%20adj",codes[as.character(input$doc_type)],"_date)&suggest=10&keywords=",mot1,or_end)}
    }
    if(input$doc_type %in% 77:78){
      z$url<-str_c("https://www.opensubtitles.org/")
    }
    if(input$doc_type == 99){
      z$url = "https://huggingface.co/datasets/dell-research-harvard/AmericanStories"
    }

    if(input$resolution=="Année"){z$resolution<-"Année"}
    if(input$resolution=="Mois"){z$resolution<-"Mois"}
    if(input$resolution=="Semaine"){z$resolution<-"Semaine"}
    
    if(input$doc_type==2){z$corpus="Livres"
    z$langue="Français"
    z$bibli="Gallica"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==56){z$corpus="Presse et livres"
    z$langue="Français"
    z$bibli="Gallica"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==1){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Gallica"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==30){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Monde"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==43){z$corpus="Presse"
    z$langue="Allemand"
    z$bibli="Deutsche Digitale Bibliothek"
    z$search_mode<-"N-gramme"}
    if((input$doc_type==0 & gallicagram==2)){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Monde"
    z$search_mode<-"N-gramme"}
    if((input$doc_type==0 & gallicagram==1)){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Gallica"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==66){z$corpus="Le Figaro"
    z$langue="Français"
    z$bibli="Le Figaro"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==67){z$corpus="L'Humanité"
    z$langue="Français"
    z$bibli="L'Humanité"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==68){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Constitutionnel"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==69){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Journal de Paris"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==70){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Moniteur Universel"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==71){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Temps"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==72){z$corpus="Presse"
    z$langue="Français"
    z$bibli="Le Petit Journal"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==77){z$corpus="Films"
    z$langue="Français"
    z$bibli="Opensubtitles / Films en français"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==78){z$corpus="Films"
    z$langue="Français"
    z$bibli="Opensubtitles / Films en anglais"
    z$search_mode<-"N-gramme"}
    if(input$doc_type==99){z$corpus="American Stories"
    z$langue="Anglais"
    z$bibli="American Stories"
    z$search_mode<-"N-gramme"}
    
    if(increment==1){tableau=z}
    else{tableau=bind_rows(tableau,z)}
    increment=increment+1
  }
  tableau$date<-as.character(tableau$date)
  if(input$doc_type!=0){memoire<<-bind_rows(tableau,memoire)}
  
  if(input$joker==F){data = list(tableau,paste(input$mot,collapse="&"),input$resolution)}
  if(input$joker==T){data = list(tableau,paste(nouvrequette,collapse="&"),input$resolution)}
  names(data) = c("tableau","mot","resolution")
  
  hide_spinner(spin_id="ngram")
  
  
  return(data)
}
