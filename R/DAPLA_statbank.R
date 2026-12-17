# -*- coding: utf-8 -*-

# user_agent
user_agent <- function() {

  user_agent <- paste0(Sys.getenv("DAPLA_ENVIRONMENT"), "-",
                       Sys.getenv("DAPLA_REGION"), "-",
                       Sys.getenv("DAPLA_SERVICE"), "-",
                       httr:::default_ua())

  if (Sys.getenv("DAPLA_REGION") == "" | Sys.getenv("DAPLA_ENVIRONMENT") == "" | Sys.getenv("DAPLA_SERVICE") == ""){
    warning("Ukjent miljø. Denne funksjonene fungerer kun på Dapla og i produksjonssonen")
  }

  return(user_agent)
}

# statbank_encrypt_request

statbank_encrypt_request <- function(laste_bruker,
                                     db = NULL) {

  if (is.null(db)){
    if (Sys.getenv("DAPLA_ENVIRONMENT") == "PROD") {
      db <- "PROD"
    } else {
      db <- "TEST"
    }
  }

  if (db == "TEST" && Sys.getenv("STATBANK_TEST_ENCRYPT_URL") != ""){
    statbank_encrypt_env <- 'STATBANK_TEST_ENCRYPT_URL'
  } else {
    statbank_encrypt_env <- 'STATBANK_ENCRYPT_URL'
  }

  # Prodsonen
  if (Sys.getenv('LOCAL_USER_PATH') == "") {
    encrypt_request <- httr::POST(
      Sys.getenv(statbank_encrypt_env),
      httr::add_headers(
        "Content-Type" = "application/json"),
      body = list(message = getPass::getPass(paste0("Lastepassord for ",  laste_bruker, " (", db, "):"))),
      encode = "json"
    )

    # DAPLA
  } else {

    encrypt_request <- httr::POST(
      Sys.getenv(statbank_encrypt_env),
      httr::add_headers(
        "Content-Type" = "application/json",
        "Authorization" = paste0("Bearer ", httr::content(httr::GET(Sys.getenv('LOCAL_USER_PATH'), httr::add_headers('Authorization' = paste0('token ', Sys.getenv("JUPYTERHUB_API_TOKEN")))))$access_token)),
      body = list(message = getPass::getPass(paste0("Lastepassord for ",  laste_bruker, " (", db, "):"))),
      encode = "json"
    )
  }

  username_encryptedpassword <- openssl::base64_encode(paste0(laste_bruker, ":", httr::content(encrypt_request)$message))
  return(username_encryptedpassword)
}


#' Funksjon for aa hente uttaksbeskrivelsen til en statistikkbanktabell
#'
#' Funksjonen `statbank_uttaksbeskrivelse` henter uttaksbeskrivelsen til en statistikkbanktabell.
#'
#' @param tabell_id Karaktervektor med tabell ID til tabellen som det skal lastes opp data til.
#' @param laste_bruker Karaktervektor med seksjonens lastebruker.
#' @param ask Boolsk. Hvis `TRUE` blir man spurt om passord til lastebrukeren. Hvis `FALSE` maa `username_encryptedpassword` foerst vaere laget med funksjonen `statbank_encrypt_request`.
#' @param username_encryptedpassword Passord som er encryptert.
#' @param boundary Numerisk vektor med tallverdien som skiller de ulike filene i opplastningen. Trenger ikke aa endres.
#' @export
#'
#' @examples
#' \dontrun{
#' uttaksbeskrivelse <- statbank_uttaksbeskrivelse("13772", "LAST330")
#'
#' uttaksbeskrivelse$Huvudtabell
#' uttaksbeskrivelse$TabellId
#' uttaksbeskrivelse$DeltabellTitler$Filnavn
#' uttaksbeskrivelse$DeltabellTitler$Filtext

#' # Variabler
#' uttaksbeskrivelse$deltabller$deltabell
#' uttaksbeskrivelse$deltabller$variabler
#' uttaksbeskrivelse$deltabller$statistikkvariabler
#' uttaksbeskrivelse$deltabller$null_prikk_missing
#' uttaksbeskrivelse$deltabller$eksempel_linje
#'
#' # Kodelister
#' uttaksbeskrivelse$kodelister$kodeliste
#' uttaksbeskrivelse$kodelister$SumIALtTotalKode
#' uttaksbeskrivelse$kodelister$koder
#' }
#' @encoding UTF-8

statbank_uttaksbeskrivelse <- function(tabell_id,
                                       laste_bruker = "",
                                       ask = TRUE,
                                       username_encryptedpassword = "",
                                       boundary = 12345,
                                       db = NULL) {
    
  if (is.null(db)){
    if (Sys.getenv("DAPLA_ENVIRONMENT") == "PROD") {
      db <- "PROD"
    } else {
      db <- "TEST"
    }
  }
    
  if (ask == TRUE){
    username_encryptedpassword <- statbank_encrypt_request(laste_bruker = laste_bruker, db = db)
  }

  if (db == "TEST" && Sys.getenv("STATBANK_TEST_BASE_URL") != ""){
    statbank_base_url_env <- "STATBANK_TEST_BASE_URL"
  } else {
    statbank_base_url_env <- "STATBANK_BASE_URL"
  }

  URL <- paste0(Sys.getenv(statbank_base_url_env), 'statbank/sos/v1/uttaksbeskrivelse?', "tableId=", tabell_id)

  uttaksbeskrivelse_res <- httr::GET(URL,
                                     httr::add_headers(
                                       'Authorization' = paste0('Basic ', username_encryptedpassword),
                                       'Content-Type' = paste0('multipart/form-data; boundary=', boundary),
                                       'Connection' = 'keep-alive',
                                       'Accept' = '*/*',
                                       'User-Agent' = user_agent()
                                     ))

  if (httr::status_code(uttaksbeskrivelse_res) %in% c(401, 403)) {
    stop("Feil brukernavn eller passord for lastebruker ", laste_bruker, " (", db, ").", call. = FALSE)
  }

  uttaksbeskrivelse <- tryCatch({
    jsonlite::fromJSON(httr::content(uttaksbeskrivelse_res, as = "text", encoding = "UTF-8"))
  }, error = function(e) {
    uttaksbeskrivelse <- rvest::html_nodes(rvest::read_html(uttaksbeskrivelse_res), "body") %>%
      as.character()
    uttaksbeskrivelse <- gsub("<.*?>", "", uttaksbeskrivelse)
    uttaksbeskrivelse <- gsub("\t", "", uttaksbeskrivelse)
    jsonlite::fromJSON(uttaksbeskrivelse)
  })

  # Sjekk om API-et returnerte en feilmelding (f.eks. ORA-01017 ved feil passord)
  if (!is.null(uttaksbeskrivelse$ExceptionMessage)) {
    if (grepl("ORA-01017|invalid username/password", uttaksbeskrivelse$ExceptionMessage, ignore.case = TRUE)) {
      stop("Feil brukernavn eller passord for lastebruker ", laste_bruker, " (", db, ").", call. = FALSE)
    } else {
      stop("Feil ved henting av uttaksbeskrivelse for tabell ", tabell_id, ": ",
           uttaksbeskrivelse$ExceptionMessage, call. = FALSE)
    }
  }

  # Sjekk om spørringen kommer tilbake tom (f.eks. feil tabell_id eller manglende tilgang)
  if (is.null(uttaksbeskrivelse) || length(uttaksbeskrivelse) == 0 ||
      is.null(uttaksbeskrivelse$deltabller) || length(uttaksbeskrivelse$deltabller$variabler) == 0) {
    stop("Uttaksbeskrivelsen for tabell ", tabell_id, " kom tilbake tom. ",
         "Sjekk at tabell_id er riktig og at lastebruker ", laste_bruker, " har tilgang til tabellen i ", db, ".",
         call. = FALSE)
  }

  return(uttaksbeskrivelse)
}

# statbank_body

statbank_body <- function(data,
                          tabell_id,
                          ask = TRUE,
                          username_encryptedpassword = "",
                          boundary = 12345, 
                          db = NULL) {
    
    if (is.null(db)){
    if (Sys.getenv("DAPLA_ENVIRONMENT") == "PROD") {
      db <- "PROD"
    } else {
      db <- "TEST"
    }
  }  

  data_all <- ""

  if (any(class(data) %in% c("data.frame", "tibble", "tbl_df", "tbl", "spec_tbl_df"))) {
    data <- list(data)
  }

  for (i in 1:length(data)) {

    filename <- statbank_uttaksbeskrivelse(tabell_id = tabell_id,
                                           ask = ask,
                                           db = db,
                                           username_encryptedpassword = username_encryptedpassword)$DeltabellTitler$Filnavn[i]
    start <- paste0("--", boundary, "\r\nContent-Disposition:form-data; filename=", filename, "\r\nContent-type:text/plain\r\n\r\n")

    data_1 <- data.frame(data[i])
    data_1 <- data_1 %>%
      dplyr::mutate_all(~format(., decimal.mark = ',')) %>% # endrer desimaltegn til komma
      dplyr::mutate_all(., stringr::str_trim) # fjerner whitespace
    data_1 <- do.call(paste, c(data_1[colnames(data_1)], sep = ";", collapse = "\r\n"))

    data_1 <- paste0(start, data_1)

    data_all <- paste0(data_all, data_1, sep = paste0("\r\n"))
  }

  data_all <- paste0(data_all, "--12345--\r\n")
  return(data_all)
}


# statbank_validering

statbank_validering <- function(data,
                                tabell_id,
                                laste_bruker,
                                username_encryptedpassword = "",
                                ask = FALSE,
                                db = NULL) {

  if (is.null(db)){
    if (Sys.getenv("DAPLA_ENVIRONMENT") == "PROD") {
      db <- "PROD"
    } else {
      db <- "TEST"
    }
  }

  uttaksbeskrivelse <- statbank_uttaksbeskrivelse(tabell_id = tabell_id,
                                                  laste_bruker = laste_bruker,
                                                  ask = ask,
                                                  username_encryptedpassword = username_encryptedpassword,
                                                  db = db)

  problemer_alle <- data.frame()
  dubletter_alle <- data.frame()

  if (class(data)[1] %in% c("data.frame", "tibble", "tbl_df", "tbl")) {
    data <- list(data)
  }

  for (i in 1:length(data)) {

    data_1 <- data.frame(data[i])

    if (nrow(data_1) == 0) {
      stop("Lastefilen for tabell ", tabell_id, " er tom (0 rader).", call. = FALSE)
    }

    if (any(is.na(data_1)) == TRUE){
      print(data_1[!complete.cases(data_1), ] )
      stop("NA (manglende verdier) er ikke tillatt i statistikkbanken. Fjern disse eller erstatt disse med gyldige verdier")
    }

    variabler <- data.frame(uttaksbeskrivelse$deltabller$variabler[i]) # OBS: kan det finnes flere i listen?
    statistikkvariabler <- data.frame(uttaksbeskrivelse$deltabller$statistikkvariabler[i])

    # Vektor med kolonnenavn #
    Klassifikasjonsvariabel <- variabler$Klassifikasjonsvariabel
    statistikkvariabler <- paste0(statistikkvariabler$Text, "_", statistikkvariabler$Enhet)

    kolonnenavn <- c(Klassifikasjonsvariabel, statistikkvariabler)

    if (!is.null(uttaksbeskrivelse$deltabller$null_prikk_missing)) {
      null_prikk_missing <-  data.frame(uttaksbeskrivelse$deltabller$null_prikk_missing[1])
      null_prikk_missing_kolonner <- paste0("kolonnenummer_", null_prikk_missing$kolonnenummer)
      kolonnenavn <- c(Klassifikasjonsvariabel, statistikkvariabler, null_prikk_missing_kolonner)
    }


    # Fjerner uten kodeliste #
    variabler_med_kodeliste <- variabler %>%
      dplyr::filter(Kodeliste_id != "-") # OBS

    variabler_uten_kodeliste <- variabler %>%
      dplyr::filter(Kodeliste_id == "-")

    # Legger til kolonnenavn #
    if (length(colnames(data_1)) != length(kolonnenavn)){
      print(paste0("OBS: antall kolonner i filen er ikke det samme som i uttaksbeskrivelsen: ", paste0(kolonnenavn, collapse = ", ")))
    }
    colnames(data_1) <- kolonnenavn # OBS

    # Dublettsjekk
    grupperingsvariabler <- c()
    for (j in 1:length(Klassifikasjonsvariabel)) {
      grupperingsvariabler <- c(grupperingsvariabler, colnames(data_1)[j])
    }

    dubletter <- data_1 %>%
      dplyr::group_by_at(grupperingsvariabler) %>%
      dplyr::filter(n()>1) %>%
      dplyr::mutate(across(everything(), as.character),
                    filnavn = uttaksbeskrivelse$DeltabellTitler$Filnavn[i],
                    problemer = "Dublett")

    data_1$filnavn <- uttaksbeskrivelse$DeltabellTitler$Filnavn[i]
    data_1$problemer <- ""

    for (k in variabler_med_kodeliste$Klassifikasjonsvariabel) {

      variabler_1 <- variabler %>%
        dplyr::filter(Klassifikasjonsvariabel == k)

      kodeliste_plassering <- which(uttaksbeskrivelse$kodelister$kodeliste == variabler_1$Kodeliste_id)
      kodeliste_navn <- uttaksbeskrivelse$kodelister$kodeliste[kodeliste_plassering]

      koder <- data.frame(uttaksbeskrivelse$kodelister$koder[kodeliste_plassering])

      data_1 <- data_1 %>%
        dplyr::mutate(problemer_2 = case_when(
          !!sym(k) %in% unique(as.character(koder$kode)) ~ "",
          TRUE ~ k
        ),
        problemer = paste0(problemer, problemer_2)) %>%
        dplyr::select(-problemer_2)
    }

    # Validering av Tid (variabler uten kodeliste, f.eks. årstall, intervall, kvartal, måned, uke)
    for (tid_var in variabler_uten_kodeliste$Klassifikasjonsvariabel) {
      tid_pos <- which(Klassifikasjonsvariabel == tid_var)
      eksempel_tid <- NULL
      if (!is.null(uttaksbeskrivelse$deltabller$eksempel_linje) &&
          length(uttaksbeskrivelse$deltabller$eksempel_linje) >= i) {
        eksempel_deler <- strsplit(as.character(uttaksbeskrivelse$deltabller$eksempel_linje[i]), ";")[[1]]
        if (length(eksempel_deler) >= tid_pos) {
          eksempel_tid <- trimws(eksempel_deler[tid_pos])
        }
      }

      # Bestem gyldig regex-mønster basert på eksempel_linje eller generelle Statbank-tidsformater
      if (!is.null(eksempel_tid) && nzchar(eksempel_tid)) {
        if (grepl("^\\d{4}$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}$"
          tid_beskrivelse <- paste0("årstall på formatet 'YYYY' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}-\\d{4}$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}-\\d{4}$"
          tid_beskrivelse <- paste0("årsintervall på formatet 'YYYY-YYYY' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}/\\d{4}$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}/\\d{4}$"
          tid_beskrivelse <- paste0("årsintervall på formatet 'YYYY/YYYY' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}K[1-4]$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}K[1-4]$"
          tid_beskrivelse <- paste0("kvartal på formatet 'YYYYK1'-'YYYYK4' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}M\\d{2}$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}M(0[1-9]|1[0-2])$"
          tid_beskrivelse <- paste0("måned på formatet 'YYYYM01'-'YYYYM12' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}H[1-2]$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}H[1-2]$"
          tid_beskrivelse <- paste0("halvår på formatet 'YYYYH1'-'YYYYH2' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{4}U\\d{2}$", eksempel_tid)) {
          tid_pattern <- "^\\d{4}U(0[1-9]|[1-4][0-9]|5[0-3])$"
          tid_beskrivelse <- paste0("uke på formatet 'YYYYU01'-'YYYYU53' (f.eks. '", eksempel_tid, "')")
        } else if (grepl("^\\d{8}$", eksempel_tid)) {
          tid_pattern <- "^\\d{8}$"
          tid_beskrivelse <- paste0("dato på formatet 'YYYYMMDD' (f.eks. '", eksempel_tid, "')")
        } else {
          tid_pattern <- "^(\\d{4}|\\d{4}[-/]\\d{4}|\\d{4}K[1-4]|\\d{4}M(0[1-9]|1[0-2])|\\d{4}H[1-2]|\\d{4}U(0[1-9]|[1-4][0-9]|5[0-3])|\\d{8}|\\d{4}-\\d{2}-\\d{2})$"
          tid_beskrivelse <- paste0("gyldig tidsformat (f.eks. '", eksempel_tid, "')")
        }
      } else {
        tid_pattern <- "^(\\d{4}|\\d{4}[-/]\\d{4}|\\d{4}K[1-4]|\\d{4}M(0[1-9]|1[0-2])|\\d{4}H[1-2]|\\d{4}U(0[1-9]|[1-4][0-9]|5[0-3])|\\d{8}|\\d{4}-\\d{2}-\\d{2})$"
        tid_beskrivelse <- "gyldig tidsformat (f.eks. årstall 'YYYY', intervall 'YYYY-YYYY', kvartal 'YYYYK1' eller måned 'YYYYM01')"
      }

      tid_verdier <- as.character(data_1[[tid_var]])
      ugyldig_tid <- !grepl(tid_pattern, tid_verdier)
      if (any(ugyldig_tid)) {
        ugyldige_eksempler <- paste(unique(tid_verdier[ugyldig_tid]), collapse = ", ")
        print(paste0("OBS: Ugyldig format for '", tid_var, "' (", ugyldige_eksempler, "). Forventet ", tid_beskrivelse, "."))
        data_1$problemer[ugyldig_tid] <- paste0(data_1$problemer[ugyldig_tid], tid_var)
      }
    }

    problemer <- data_1 %>%
      # dplyr::filter(problemer != "")
      dplyr::filter(problemer != "" | is.na(problemer))

    problemer_alle <- rbind(problemer_alle, problemer)
    dubletter_alle <- rbind(dubletter_alle, dubletter)

  }

  problemer_alle <- rbind(problemer_alle, dubletter_alle)

  if (nrow(problemer_alle)>0) {
    problemer_alle <- problemer_alle %>%
      dplyr::relocate(filnavn, problemer) %>%
      dplyr::distinct()
    return(problemer_alle)
  } else {
    print(paste0("Ingen ugyldige verdier eller dubletter for tabell ", tabell_id))
  }
}

#' Funksjon for aa hente initialene til paalogget bruker
#'
#' Funksjonen `initialer_funk` henter initialene til brukeren som er paalogget Jupyterlab/RStudio.
#'
#' @param lastefil Navn av fil til å laste opp
#' @returns Karaktervektor med initialer (vanligvis tre siffer)
#'
#' @export
#'
#' @examples
#' \dontrun{
#' initialer_funk()
#'}
#' @encoding UTF-8

initialer_funk <- function(lastefil) {
  if (grepl("ON_PREM", user_agent())) {
    initialer <- Sys.getenv('USER')
  }
  if (grepl("BIP", user_agent())) {
    initialer <- gsub("@ssb.no", "", Sys.getenv('JUPYTERHUB_USER'))
  }
  if (grepl("DAPLA_LAB", user_agent())) {
    initialer <- gsub("@ssb.no", "", Sys.getenv('DAPLA_USER'))
  }
  if (!exists("initialer")) {
    warning("Finner ikke initialer")
  }
  return(initialer)
}



#' Funksjon for aa laste opp data fra Jupyterlab til Statistikkbanken
#'
#' Funksjonen `statbank_lasting` laster opp data fra Jupyterlab til Statistikkbanken. Det er mulig aa laste opp objekter direkte eller ved aa oppgi filsti til en eller flere .parquet-filer som er lagret i en Google Cloud Storage bucket (DAPLA) eller paa Linux (produksjonssonen).
#'
#' @param lastefil Objekt eller en liste med objekter som inneholder dataene som skal lastes opp. Det er ogsaa mulig aa oppgi en karaktervektor med filnavn til .parquet-filer lagret i en Google Cloud Storage bucket (DAPLA) eller paa Linux (produksjonssonen). Filstien oppgis under `lastefilsti`.
#' @param lastefilsti Karaktervektor med filsti til en Google Cloud Storage bucket hvor lastefilene (.parquet) er plassert. Dersom man laster opp objekter direkte kan denne staa blank.
#' @param tabell_id Karaktervektor med tabell ID til tabellen som det skal lastes opp data til.
#' @param laste_bruker Karaktervektor med seksjonens lastebruker.
#' @param publiseringsdato Karaktervektor med publiseringsdato. Formatet skal vaere "YYYY-MM-DD".
#' @param initialer Karaktervektor med initialer til personen som laster opp dataene (og som mottar e-post med lastelogg). Initialer hentes fra miljoevariabel i Jupyter saa dersom det ikke er en annen person enn brukeren som kjoerer programmet som skal motta e-post kan denne staa blank.
#' @param autooverskriv Numerisk vektor. Standardverdi er satt til 1.
#' @param autogodkjenn Numerisk vektor. 0: manuell, 1: automatisk (umiddelbart), 2: JIT (just-in-time). Standardverdi er satt til 2.
#' @param boundary Numerisk vektor med tallverdien som skiller de ulike filene i opplastningen. Trenger ikke aa endres.
#' @param ask Boolsk. Hvis `TRUE` blir man spurt om passord til lastebrukeren. Hvis `FALSE` maa `username_encryptedpassword` foerst vaere laget med funksjonen `statbank_encrypt_request`.
#' @param username_encryptedpassword Passord som er encryptert.
#' @param validering Boolsk. Valideringssjekk for aa oppdage vanlige lastefeil foer tabellen lastes opp.
#' @export
#'
#' @examples
#' \dontrun{
#' transfer_log <- statbank_lasting(lastefil = roykalderkj1,
#'                                  tabell_id = "05307",
#'                                  laste_bruker = "LAST330",
#'                                  publiseringsdato = "2022-12-31")
#' transfer_log
#'
#' transfer_log <- statbank_lasting(lastefil = "roykalderkj1.parquet",
#'                                  lastefilsti = "ssb-prod-spesh-personell-data-kilde",
#'                                  tabell_id = "05307",
#'                                  laste_bruker = "LAST330",
#'                                  publiseringsdato = "2022-12-31")
#' transfer_log
#' }
#' @encoding UTF-8
statbank_lasting <- function(lastefil,
                             lastefilsti = "",
                             tabell_id,
                             laste_bruker,
                             publiseringsdato,
                             initialer = initialer_funk(),
                             autooverskriv = 1,
                             autogodkjenn = 2,
                             boundary = 12345,
                             ask = TRUE,
                             username_encryptedpassword = "",
                             validering = TRUE,
                             db = NULL) {

  if (is.null(db)){
    if (Sys.getenv("DAPLA_ENVIRONMENT") == "PROD") {
      db <- "PROD"
    } else {
      db <- "TEST"
    }
  }



  if (class(tabell_id) == "numeric"){
    print("OBS: tabell-ID er numerisk, denne maa ha en karakterverdi (legg til fnutter)")
  }

  publiseringsdato_dato <- as.Date(publiseringsdato, format = "%Y-%m-%d")
  if (is.na(publiseringsdato_dato)) {
    stop("Ugyldig format på publiseringsdato ('", publiseringsdato, "'). Formatet må være 'YYYY-MM-DD'.", call. = FALSE)
  }

  if (publiseringsdato_dato <= Sys.Date()) {
    stop("OBS: publiseringsdato må settes til en dato frem i tid (angitt: ", publiseringsdato, ").", call. = FALSE)
  }

  if (weekdays(as.POSIXlt(publiseringsdato)) %in% c("Saturday", "Sunday")) {
    print("OBS: publiseringsdato er satt til en helg. Er dette med vilje?")
  }

  if (as.POSIXlt(publiseringsdato)-as.POSIXlt(Sys.Date()) > 120) {
    print("OBS: publiseringsdato kan ikke settes mer enn 120 dager frem i tid")
  }


  if (any(class(lastefil) %in% c("data.frame", "tibble", "tbl_df", "tbl", "spec_tbl_df"))) {
    lastefil <- as.data.frame(lastefil)
  }

  if (class(lastefil) == "character" & length(lastefil)==1){
    lastefil <- read_SSB(paste0(lastefilsti, "/", lastefil))
    lastefil <- list(lastefil)
  }

  if (class(lastefil) == "character" & length(lastefil)>1){

    lastefil_alle <- list()
    for (i in lastefil){

      lastefil_1 <- read_SSB(paste0(lastefilsti, "/", i))
      lastefil_alle[[i]] <- lastefil_1
    }
    lastefil <- lastefil_alle
  }

  if (ask == TRUE){
    username_encryptedpassword <- statbank_encrypt_request(laste_bruker = laste_bruker, db = db)
  }


  if (validering == TRUE) {
    validering <- statbank_validering(data = lastefil,
                                      tabell_id = tabell_id,
                                      laste_bruker = laste_bruker,
                                      username_encryptedpassword = username_encryptedpassword,
                                      ask = FALSE,
                                      db = db)

    if (length(validering)>1) {
      print(paste0("Ugyldige verdier eller dubletter finnes for tabell ", tabell_id, ". Lasteoppdrag ikke startet."))
      return(validering)
      stop()
    }

  }


  uttaksbeskrivelse <- statbank_uttaksbeskrivelse(tabell_id = tabell_id,
                                                  laste_bruker = laste_bruker,
                                                  ask = FALSE,
                                                  username_encryptedpassword = username_encryptedpassword,
                                                  db = db)

  if ((any(class(lastefil) %in% c("data.frame", "tibble", "tbl_df", "tbl", "spec_tbl_df")) & length(uttaksbeskrivelse$DeltabellTitler$Filnavn) != 1) |
      (any(class(lastefil) %in% c("list") & length(uttaksbeskrivelse$DeltabellTitler$Filnavn) != length(lastefil)))){
    print(paste0("Antall lastefiler er ikke korrekt. I tabell ", tabell_id, " maa foelgende lastefiler spesifiseres: ",
                 paste0(uttaksbeskrivelse$DeltabellTitler$Filnavn, collapse = ", ")))
    stop()
  }

  body <- statbank_body(data = lastefil, tabell_id = tabell_id, ask = FALSE, username_encryptedpassword = username_encryptedpassword, db = db)


  if (db == "TEST" && Sys.getenv("STATBANK_TEST_BASE_URL") != ""){
    statbank_base_url_env <- 'STATBANK_TEST_BASE_URL'
  } else {
    statbank_base_url_env <- 'STATBANK_BASE_URL'
  }


  url_transfer <- paste0(paste0(Sys.getenv(statbank_base_url_env), 'statbank/sos/v1/DataLoader?'),
                         "initialier=", initialer,
                         # "&hovedtabell=", tabell_id, # Skal ogsaa fungere med tabell_id (men gjoer ikke det i PROD)
                         "&hovedtabell=", uttaksbeskrivelse$Huvudtabell,
                         "&publiseringsdato=", publiseringsdato,
                         "&fagansvarlig1=", initialer,
                         "&fagansvarlig2=", initialer,
                         "&auto_overskriv_data=", autooverskriv,
                         "&auto_godkjenn_data=", autogodkjenn)


  transfer_log <- httr::POST(url_transfer,
                             httr::add_headers(
                               'Authorization' = paste0('Basic ', username_encryptedpassword),
                               'Content-Type' = paste0('multipart/form-data; boundary=', boundary),
                               'Connection' = 'keep-alive',
                               'Accept-Encoding' = 'gzip, deflate, br',
                               'Accept' = '*/*'),
                             'User-Agent' = user_agent(),
                             body = list(raw = body))



  if (httr::content(transfer_log)$TotalResult$Status == "Success") {
    print("Lasting vellykket!")
    return(transfer_log)
    stop()
  }


  if (httr::content(transfer_log)$TotalResult$Status == "Failure") {
    print("Lasting mislyktes")
    return(transfer_log)
  }


  if (httr::content(transfer_log)$TotalResult$Status == "Failure" & try(grepl("brudd paa unik skranke", httr::content(transfer_log)$ItemResults[[1]]$Exception$Message))) {
    print("Lasting mislyktes. Kan skyldes at forrige opplasting ikke er ferdig. Vent noen minutter og proev igjen.")
    return(transfer_log)
  }

  if (httr::content(transfer_log)$TotalResult$Status == "Failure" & try(!grepl("brudd paa unik skranke", httr::content(transfer_log)$ItemResults[[1]]$Exception$Message))) {
    print("Lasting mislyktes")
    return(transfer_log)
  }
}
