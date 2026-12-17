#' Opprett mappestruktur
#'
#' Funksjonen oppretter en standard mappestruktur basert på en filsti til en arbeidsmappe, og returnerer en liste
#' som inneholder stiene til hver undermappe. Det er også mulig å spesifisere en valgfri parameter `periode`
#' for å opprette en undermappe med det navnet i hver av hovedmappene.
#'
#' @param arbeidsmappe En karakterstreng som spesifiserer hovedmappen der de nye undermappene skal opprettes.
#' Hvis denne stien slutter med en skråstrek (`/`), fjernes den automatisk. Dersom `arbeidsmappe` ikke
#' eksisterer, vil funksjonen automatisk opprette den.
#' @param mapper En karaktervektor som inneholder navnene på undermappene som skal opprettes. Standardverdien er
#' `c("inndata", "klargjorte-data", "statistikk", "utdata")`. Det er mulig å legge til flere mapper (f.eks. "oppdrag").
#' @param periode En valgfri karakterstreng som spesifiserer en undermappe som opprettes i hver av hovedmappene.
#' Hvis denne ikke er spesifisert (default er `NULL`), opprettes ingen slike undermapper.
#'
#' @details
#' Denne funksjonen går gjennom en liste av mapper, og for hver mappe:
#' - Fjerner en eventuell avsluttende skråstrek (`/`) fra hovedmappen.
#' - Oppretter `arbeidsmappe` dersom den ikke allerede finnes.
#' - Oppretter undermappen inne i arbeidsmappen dersom den ikke allerede eksisterer.
#' - Hvis `periode` er spesifisert, oppretter funksjonen også en undermappe med navnet spesifisert av `periode`
#'   i hver hovedmappe.
#' - Erstatt bindestreker i undermappenavn med understrek for å lage gyldige variabelnavn.
#' - Samler hver undermappe-sti i en liste og returnerer denne listen.
#'
#' Variabelnavnene i listen har formatet `mappe_navn_mappe`, der eventuelle bindestreker i mappe-navn
#' erstattes med understrek.
#'
#' @return En liste der hver nøkkel er navnet på en undermappe (med understrek i stedet for bindestreker),
#' og verdiene er de fulle stiene til de respektive mappene.
#'
#' @examples
#' # Opprett standard mappestruktur i en mappe "prosjekt"
#' mapper <- opprett_mappestruktur("prosjekt")
#' print(mapper)
#'
#' # Opprett en egendefinert mappestruktur
#' mapper <- opprett_mappestruktur("analyse", mapper = c("data", "output", "figurer"))
#' print(mapper)
#'
#' # Opprett mappestruktur med en spesifikk periode (f.eks. "2024" eller "2024-Q1")
#' mapper <- opprett_mappestruktur("prosjekt", periode = "2024")
#' print(mapper)
#'
#' # Eksempel på hvordan stiene fra listen kan tilordnes til individuelle variabler
#' mappestruktur <- opprett_mappestruktur("prosjekt")
#'
#' inndata_mappe <- mappestruktur$inndata_mappe
#' klargjorte_data_mappe <- mappestruktur$klargjorte_data_mappe
#' statistikk_mappe <- mappestruktur$statistikk_mappe
#' utdata_mappe <- mappestruktur$utdata_mappe
#'
#' @export
opprett_mappestruktur <- function(arbeidsmappe,
                                  mapper = c("inndata", "klargjorte-data", "statistikk", "utdata"),
                                  periode = NULL) {
  
  # Fjerner eventuell avsluttende "/" fra arbeidsmappe først
  arbeidsmappe <- sub("/$", "", arbeidsmappe)
  
  # Opprett en tom liste for å lagre stier
  mapper_liste <- list()
  
  # Itererer over listen av mapper
  for (mappe in mapper) {
    # Lag full sti til mappen
    full_mappe_path <- file.path(arbeidsmappe, mappe)
    
    # Oppretter mappen om den ikke finnes
    if (!dir.exists(full_mappe_path)) {
      dir.create(full_mappe_path, recursive = TRUE)
    }
    
    # Hvis 'periode' er spesifisert, opprett undermappe med det navnet og oppdater stien
    if (!is.null(periode)) {
      full_mappe_path <- file.path(full_mappe_path, periode)
      
      # Oppretter undermappen om den ikke finnes
      if (!dir.exists(full_mappe_path)) {
        dir.create(full_mappe_path, recursive = TRUE)
      }
    }
    
    # Sørg for at stien slutter med "/"
    full_mappe_path <- paste0(rtrim(full_mappe_path, "/"), "/")
    
    # Erstatt bindestrek med understrek i variabelnavn
    var_navn <- gsub("-", "_", paste0(mappe, "_mappe"))  # F.eks. "klargjorte_data_mappe"
    
    # Legg stien inn i listen
    mapper_liste[[var_navn]] <- full_mappe_path
  }
  
  # Returnerer listen med mapper
  return(mapper_liste)
}

# Hjelpefunksjon for å fjerne avsluttende skråstreker fra en filsti
rtrim <- function(x, char = "/") {
  sub(paste0(char, "$"), "", x)
}


#' Finn versjonsnummer fra et filnavn
#'
#' Funksjonen finner og returnerer versjonsnummeret fra et filnavn som følger en navnestandard
#' der versjonsnummeret er spesifisert etter `_v`, etterfulgt av et eller flere siffer.
#' Dersom filen ikke er versjonert i henhold til denne standarden, returnerer funksjonen `FALSE`.
#'
#' @param fil En karakterstreng som representerer filnavnet hvor funksjonen skal søke etter et
#' versjonsnummer.
#'
#' @details
#' Funksjonen forventer at filnavnet inneholder et versjonsnummer etter mønsteret `_v` fulgt av ett eller flere siffer.
#' For eksempel vil et filnavn som `rapport_v2.csv` returnere `2` som versjonsnummer.
#'
#' Dersom filnavnet ikke inneholder et versjonsnummer i dette formatet, vil funksjonen returnere `FALSE`
#' og gi en advarsel om at filen ikke er versjonert i henhold til navnestandarden. Se
#' [navnestandarden](https://manual.dapla.ssb.no/statistikkere/navnestandard.html) for mer informasjon.
#'
#' Funksjonen gir også en advarsel dersom filnavnet inneholder stor "V" i stedet for liten "v", siden det forventes at
#' versjonsnummeret skal markeres med små bokstaver (`_v`).
#'
#' @return Versjonsnummeret som et heltall (integer) dersom det finnes, ellers `FALSE` dersom filen
#' ikke følger versjonsstandard.
#'
#' @examples
#' # Finn versjonsnummer fra et gyldig filnavn
#' finn_versjon("rapport_v2.csv")  # Returnerer 2
#'
#' # Filnavn uten versjonsnummer (advarsel vil gis)
#' finn_versjon("rapport.csv")  # Returnerer advarsel og FALSE
#'
#' # Filnavn med stor "V" (advarsel vil gis)
#' finn_versjon("rapport_V2.csv")  # Returnerer advarsel og FALSE
#'
#' @export
finn_versjon <- function(fil) {
  
  # Sjekk om filnavnet inneholder stor "V"
  if (grepl("_V", fil)) {
    stop("Filnavnet inneholder stor 'V' i stedet for liten 'v'. Funksjonen forventer '_v' med små bokstaver.")
    
    versjon <- FALSE
    
  } else if (!grepl(".*_v\\d{1,}\\..*$", fil)) {
    
    # Gi en advarsel om at filen ikke er versjonert riktig, men bare hvis det ikke var en stor 'V'
    stop("Filen er ikke versjonert i henhold til navnestandarden. ",
         "Se https://manual.dapla.ssb.no/statistikkere/navnestandard.html for mer informasjon.")
    
    versjon <- FALSE
    
  } else {
    
    ## Vi henter ut versjonsnummeret ved å erstatte hele filnavnet med
    ## tallene etter "_v"
    
    versjon <- as.integer(gsub(pattern = ".*_v(\\d{1,})\\..*$",
                               replacement = "\\1",
                               x = fil))
  }
  
  return(versjon)
}


#' Lag versjonert filsti
#'
#' Funksjonen genererer en filsti for en versjonert fil basert på et gitt filnavn. Den kan enten
#' finne siste versjon av en fil eller lage en ny versjon av filen.
#'
#' @param fil En karakterstreng som representerer filstien til filen som skal versjoneres.
#' @param versjon Angir hvordan versjonsnummeret skal håndteres. Kan være `"siste"` for å hente siste versjon,
#' `"ny"` for å lage en ny versjon, eller et heltall som spesifiserer en bestemt versjon. Standardverdien er `"siste"`.
#'
#' @details
#' Funksjonen tar et filnavn og sjekker om det er versjonert i henhold til et mønster der versjonsnummeret er angitt etter `_v`,
#' etterfulgt av ett eller flere siffer (f.eks. `_v1`, `_v2`). Den kan enten hente siste versjon, lage en ny versjon, eller returnere en
#' spesifikk versjon av filen hvis det er angitt.
#'
#' Hvis filen ikke eksisterer i den angitte mappen, eller hvis den ikke inneholder en gyldig versjon, vil funksjonen stoppe med en feilmelding.
#'
#' Når `versjon = "ny"`, vil funksjonen generere et nytt filnavn med versjonsnummer som er én høyere enn det høyeste eksisterende nummeret.
#' Hvis `versjon = "siste"`, returneres stien til den siste versjonen av filen. Hvis et spesifikt versjonsnummer er oppgitt som et heltall,
#' vil funksjonen returnere stien til denne versjonen hvis den eksisterer.
#'
#' @return En karakterstreng som representerer filstien til den versjonerte filen. Funksjonen stopper med en feilmelding hvis
#' den ikke kan finne eller opprette en versjonert filsti i henhold til de angitte kriteriene.
#'
#' @examples
#' \dontrun{
#' # Lag en ny versjon av filen "data.parquet" i mappen "prosjekt"
#' lag_versjonert_filsti("prosjekt/data_v1.parquet", versjon = "ny")
#'
#' # Hent stien til siste versjon av filen "data.parquet"
#' lag_versjonert_filsti("prosjekt/data_v1.parquet", versjon = "siste")
#'
#' # Hent stien til en spesifikk versjon (versjon 3) av filen "data.parquet"
#' lag_versjonert_filsti("prosjekt/data_v1.parquet", versjon = 3)
#'
#'}
#' @export
lag_versjonert_filsti <- function(fil,
                                  versjon = "siste") {
  
  if (versjon == "uversjonert"){
    return(fil)
  }
  
  mappe <- dirname(fil)
  
  # Sjekk om mappen eksisterer
  if (!dir.exists(mappe)) stop("Fant ikke angitt mappe: ", mappe)
  
  # Fjern eventuell versjonsinformasjon fra basenavnet
  basenavn <- gsub(pattern = "_v\\d{1,}$",
                   replacement = "",
                   x = tools::file_path_sans_ext(basename(fil)))
  
  filendelse <- tools::file_ext(fil)
  
  # Opprett filsti for midlertidig arbeidsfil (v0)
  if (identical(versjon, "v0") || identical(versjon, 0) || identical(versjon, 0L)) {
    return(paste0(mappe, "/", basenavn, "_v0.", filendelse))
  }
  
  # Hent alle filer i mappen som matcher basenavnet
  filer <- list.files(mappe, basenavn)
  
  # Hvis vi skal lage en ny versjon og det ikke finnes filer fra før
  if (versjon != "ny" & length(filer) == 0) {
    stop("Fant ingen filer som matchet ", basenavn, " i ", mappe, ".")
  }
  
  # Kun ferdig versjonerte filer (>= v1) regnes som eksisterende versjoner
  versjonerte_filer <- filer[grepl("_v[1-9]\\d*\\..*$", filer)]
  
  if (length(versjonerte_filer) == 0) {
    # Ingen versjonerte filer funnet
    if (versjon == "ny") {
      ny_versjon <- 1
    } else if (versjon == "siste" || ((versjon %% 1) == 0)) {
      stop("Fant ingen versjonerte filer i ", mappe, ".")
    }
  } else {
    # Hent alle versjoner fra filene
    versjoner <- vapply(versjonerte_filer, finn_versjon, integer(1))
    if (versjon == "ny") {
      ny_versjon <- max(versjoner) + 1
    } else if (versjon == "siste") {
      ny_versjon <- max(versjoner)
    } else if ((versjon %% 1) == 0) {
      if (!versjon %in% versjoner) {
        stop("Fant ikke versjon ", versjon, ".")
      } else {
        # Versjon er et gyldig heltall, så vi bruker det uendret
        ny_versjon <- versjon
      }
    }
  }
  
  # Lag den nye filstien basert på versjonen
  ny_filsti <- paste0(mappe, "/", basenavn, "_v", ny_versjon, ".", filendelse)
  
  # Håndtering for ny versjon
  if (versjon == "ny") {
    if (file.exists(ny_filsti)) {
      stop("Genererte et filnavn som allerede eksisterer i angitt mappe.")
    } else {
      return(ny_filsti)
    }
  } else if (versjon == "siste" || ((versjon %% 1) == 0)) {
    if (!file.exists(ny_filsti)) {
      stop("Klarte ikke å finne siste versjon. ",
           "Pass på at alle filer i mappen slutter med ",
           "_v{versjonsnummer}.{filendelse}")
    } else {
      return(ny_filsti)
    }
  }
}


#' Sjekk for endringer i rader og kolonner mellom siste og nyeste versjon av en fil
#'
#' Funksjonen sammenligner antall rader og kolonner, samt kolonnenavnene, i den siste versjonerte filen
#' med tilsvarende i en ny fil for å se om det har skjedd endringer i struktur.
#'
#' @param filsti En karakterstreng som representerer filstien til den nyeste versjonen av filen.
#' Funksjonen finner selv den siste versjonerte filen ved å bruke \code{\link{lag_versjonert_filsti}}.
#'
#' @details
#' Funksjonen åpner den siste versjonerte filen i en gitt sti ved hjelp av \code{\link{lag_versjonert_filsti}} og sammenligner
#' antall rader og kolonner, samt kolonnene (navn og antall), med de i den nye filen som er angitt av `filsti`.
#' Det kontrolleres først om antallet rader eller kolonner har endret seg. Deretter kontrolleres det om navnene på kolonnene
#' har endret seg. Hvis det er en endring i enten antall rader, antall kolonner eller kolonnenavnene, returnerer funksjonen `TRUE`.
#' Hvis ingen endringer oppdages, returneres `FALSE`.
#'
#' @return Funksjonen returnerer en logisk verdi:
#' \itemize{
#'   \item `TRUE`: Hvis det har skjedd endringer i antall rader, antall kolonner eller kolonnenavn mellom den siste versjonerte filen og den nye filen.
#'   \item `FALSE`: Hvis det ikke er noen endringer i rader eller kolonner.
#' }
#'
#' @examples
#' \dontrun{
#' # Sjekk om det er endringer i rader eller kolonner mellom siste versjon og ny fil
#' sjekk_endring_rader_kolonner("prosjekt/data.parquet")
#'
#'}
#' @export
sjekk_endring_rader_kolonner <- function(filsti,
                                         versjon_1 = "uversjonert",
                                         versjon_2 = "siste") {
  
  # Hent antall rader og kolonner fra siste versjonerte fil
  data_siste <- arrow::open_dataset(lag_versjonert_filsti(filsti, versjon_2))
  dim_siste <- dim(data_siste)
  
  # Hent antall rader og kolonner fra ny fil
  data_ny <- arrow::open_dataset(lag_versjonert_filsti(filsti, versjon_1))
  dim_ny <- dim(data_ny)
  
  # Sjekk om antall rader eller kolonner er forskjellige
  if (!identical(dim_siste, dim_ny)) {
    return(TRUE)  # Returnerer TRUE hvis antall rader eller kolonner er forskjellige
  }
  
  # Hent kolonner fra siste versjonerte fil
  kolonnenavn_siste <- data_siste$schema$names
  
  # Hent kolonner fra ny fil
  kolonnenavn_ny <- data_ny$schema$names
  
  # Sjekk om det er endringer i kolonnenavn eller antall kolonner
  if ((length(kolonnenavn_siste) != length(kolonnenavn_ny)) |
      !identical(sort(kolonnenavn_siste), sort(kolonnenavn_ny))) {
    endring_kolonner <- TRUE
  } else {
    endring_kolonner <- FALSE
  }
  
  return(endring_kolonner)
}


#' Sjekk for endringer i datatyper mellom siste og nyeste versjon av en fil
#'
#' Funksjonen sammenligner datatypene til kolonnene i den siste versjonerte filen med datatypene i en ny fil
#' for å se om det har skjedd endringer i datatypene for kolonnene.
#'
#' @param filsti En karakterstreng som representerer filstien til den nyeste versjonen av filen.
#' Funksjonen finner selv den siste versjonerte filen ved å bruke \code{\link{lag_versjonert_filsti}}.
#' @param versjon_1 Tekststreng som angir første versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"uversjonert"`.
#' @param versjon_2 Tekststreng som angir andre versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"siste"`.
#'
#' @details
#' Funksjonen åpner den siste versjonerte filen i en gitt sti ved hjelp av \code{\link{lag_versjonert_filsti}} og sammenligner
#' kolonnenavn og datatyper med de i den nye filen som er angitt av `filsti`. Det kontrolleres om datatypene for
#' kolonnene har endret seg mellom den siste versjonen og den nye filen. Hvis det er en endring i datatypene, returnerer funksjonen `TRUE`.
#' Hvis ingen endringer oppdages, returneres `FALSE`.
#'
#' @return Funksjonen returnerer en logisk verdi:
#' \itemize{
#'   \item `TRUE`: Hvis det har skjedd endringer i datatypene til kolonnene mellom den siste versjonerte filen og den nye filen.
#'   \item `FALSE`: Hvis det ikke er noen endringer i datatypene.
#' }
#'
#' @examples
#' \dontrun{
#' # Sjekk om det er endringer i datatypene mellom siste versjon og ny fil
#' sjekk_endring_datatype("prosjekt/data.parquet")
#'
#'}
#' @export
sjekk_endring_datatype <- function(filsti,
                                   versjon_1 = "uversjonert",
                                   versjon_2 = "siste") {
  
  ds_1 <- arrow::open_dataset(lag_versjonert_filsti(filsti, versjon_1))
  ds_2 <- arrow::open_dataset(lag_versjonert_filsti(filsti, versjon_2))
  
  felles_kol <- intersect(ds_1$schema$names, ds_2$schema$names)
  typer_1 <- stats::setNames(
    vapply(felles_kol, function(k) ds_1$schema$GetFieldByName(k)$type$ToString(), character(1)),
    felles_kol
  )
  typer_2 <- stats::setNames(
    vapply(felles_kol, function(k) ds_2$schema$GetFieldByName(k)$type$ToString(), character(1)),
    felles_kol
  )
  
  !identical(typer_1, typer_2)
}

#' Sjekk for endringer i sum for numeriske kolonner mellom siste og nyeste versjon av en fil
#'
#' Denne funksjonen sjekker om det har skjedd noen endringer i summene av de numeriske kolonnene mellom den siste versjonerte filen og en ny fil for å se om det har skjedd endringer i dataene.
#' Funksjonen sammenligner datasett ved å beregne summen av numeriske kolonner direkte i Arrow C++, og deretter sjekke om det finnes forskjeller.
#'
#' @param filsti En tekststreng som spesifiserer filstien til det nye datasettet som skal sammenlignes.
#' Funksjonen forventer at det finnes en tidligere versjonert fil på samme plassering.
#' @param versjon_1 Tekststreng som angir første versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"uversjonert"`.
#' @param versjon_2 Tekststreng som angir andre versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"siste"`.
#'
#' @return En logisk verdi (\code{TRUE} eller \code{FALSE}). Returnerer \code{TRUE} hvis det er endringer i summen av numeriske kolonner mellom de to datasettene, og \code{FALSE} hvis det ikke er noen endringer.
#'
#' @details Funksjonen kopierer filene sekvensielt til lokal midlertidig fil for å unngå trege tilfeldige lesinger over GCS FUSE, leser dem som Arrow-tabeller i C++ (\code{as_data_frame = FALSE}) og summerer alle numeriske kolonner (\code{int8}--\code{int64}, \code{uint8}--\code{uint64}, \code{float}, \code{double}) med \code{arrow::call_function("sum", ...)}.
#' Dersom det er noen forskjeller i summene utover numerisk toleranse (\code{.Machine$double.eps^0.5}), returnerer funksjonen \code{TRUE}.
#'
#' @import arrow dplyr arsenal
#'
#' @examples
#' \dontrun{
#' # Sjekk om det er endringer i verdiene mellom siste versjon og ny fil
#' sjekk_endring_sum("prosjekt/data.parquet")
#'
#'}
#' @export
sjekk_endring_sum <- function(filsti,
                              versjon_1 = "uversjonert",
                              versjon_2 = "siste") {
  
  fil_1 <- lag_versjonert_filsti(filsti, versjon_1)
  fil_2 <- lag_versjonert_filsti(filsti, versjon_2)
  
  tmp_1 <- tempfile(pattern = "versjon_sum_1_", fileext = ".parquet")
  tmp_2 <- tempfile(pattern = "versjon_sum_2_", fileext = ".parquet")
  on.exit({
    unlink(c(tmp_1, tmp_2))
    if (exists("t_1", inherits = FALSE)) rm(t_1)
    if (exists("t_2", inherits = FALSE)) rm(t_2)
    gc(FALSE)
  })
  file.copy(from = fil_1, to = tmp_1, overwrite = TRUE)
  file.copy(from = fil_2, to = tmp_2, overwrite = TRUE)
  
  if (isTRUE(file.size(tmp_1) == file.size(tmp_2)) &&
      identical(unname(tools::md5sum(tmp_1)), unname(tools::md5sum(tmp_2)))) {
    return(FALSE)
  }
  
  t_1 <- arrow::read_parquet(tmp_1, as_data_frame = FALSE)
  t_2 <- arrow::read_parquet(tmp_2, as_data_frame = FALSE)
  
  num_typer <- c("int8", "int16", "int32", "int64", "uint8", "uint16", "uint32", "uint64", "float", "double")
  kol_1 <- t_1$schema$names
  kol_2 <- t_2$schema$names
  num_kol_1 <- kol_1[vapply(kol_1, function(k) t_1$schema$GetFieldByName(k)$type$ToString() %in% num_typer, logical(1))]
  num_kol_2 <- kol_2[vapply(kol_2, function(k) t_2$schema$GetFieldByName(k)$type$ToString() %in% num_typer, logical(1))]
  
  if (!identical(num_kol_1, num_kol_2)) {
    return(TRUE)
  }
  
  tol <- .Machine$double.eps^0.5
  for (kol in num_kol_1) {
    s_1 <- as.numeric(arrow::call_function("sum", t_1[[kol]])$as_vector())
    s_2 <- as.numeric(arrow::call_function("sum", t_2[[kol]])$as_vector())
    if (!isTRUE(all.equal(s_2, s_1, tolerance = tol))) {
      return(TRUE)
    }
  }
  
  FALSE
}


#' Sjekk for endringer i verdier mellom siste og nyeste versjon av en fil
#'
#' Funksjonen sammenligner innholdet (verdiene) i den siste versjonerte filen med en ny fil for å se om det har skjedd endringer i dataene.
#'
#' @param filsti En karakterstreng som representerer filstien til den nyeste versjonen av filen.
#' Funksjonen finner selv den siste versjonerte filen ved å bruke \code{\link{lag_versjonert_filsti}}.
#' @param versjon_1 Tekststreng som angir første versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"uversjonert"`.
#' @param versjon_2 Tekststreng som angir andre versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"siste"`.
#'
#' @details
#' Funksjonen sjekker først om filene er byte-identiske via filstørrelse og \code{tools::md5sum()}.
#' Dersom de ikke er byte-identiske, leses begge filene som Arrow-tabeller i C++ (\code{as_data_frame = FALSE}) uten å konvertere til R \code{data.frame} eller \code{sf},
#' og kolonnevise verdier sammenlignes med \code{Equals()} (med numerisk toleranse \code{.Machine$double.eps^0.5} for flyttallskolonner).
#' Hvis det finnes forskjeller, returnerer funksjonen `TRUE`. Hvis ingen forskjeller oppdages, returneres `FALSE`.
#'
#' @return Funksjonen returnerer en logisk verdi:
#' \itemize{
#'   \item `TRUE`: Hvis det har skjedd endringer i verdiene mellom den siste versjonerte filen og den nye filen.
#'   \item `FALSE`: Hvis det ikke er noen endringer i verdiene.
#' }
#'
#' @examples
#' \dontrun{
#' # Sjekk om det er endringer i verdiene mellom siste versjon og ny fil
#' sjekk_endring_verdier("prosjekt/data.parquet")
#'
#'}
#' @export
sjekk_endring_verdier <- function(filsti,
                                  versjon_1 = "uversjonert",
                                  versjon_2 = "siste") {
  
  fil_1 <- lag_versjonert_filsti(filsti, versjon_1)
  fil_2 <- lag_versjonert_filsti(filsti, versjon_2)
  
  tmp_1 <- tempfile(pattern = "versjon_verdier_1_", fileext = ".parquet")
  tmp_2 <- tempfile(pattern = "versjon_verdier_2_", fileext = ".parquet")
  on.exit({
    unlink(c(tmp_1, tmp_2))
    if (exists("t_1", inherits = FALSE)) rm(t_1)
    if (exists("t_2", inherits = FALSE)) rm(t_2)
    gc(FALSE)
  })
  file.copy(from = fil_1, to = tmp_1, overwrite = TRUE)
  file.copy(from = fil_2, to = tmp_2, overwrite = TRUE)
  
  if (isTRUE(file.size(tmp_1) == file.size(tmp_2)) &&
      identical(unname(tools::md5sum(tmp_1)), unname(tools::md5sum(tmp_2)))) {
    return(FALSE)
  }
  
  t_1 <- arrow::read_parquet(tmp_1, as_data_frame = FALSE)
  t_2 <- arrow::read_parquet(tmp_2, as_data_frame = FALSE)
  
  if (!identical(dim(t_1), dim(t_2))) {
    return(TRUE)
  }
  
  kol_1 <- t_1$schema$names
  kol_2 <- t_2$schema$names
  if (!identical(kol_1, kol_2)) {
    return(TRUE)
  }
  
  tol <- .Machine$double.eps^0.5
  for (kol in kol_1) {
    if (!t_1[[kol]]$Equals(t_2[[kol]])) {
      kol_type <- t_1$schema$GetFieldByName(kol)$type$ToString()
      if (kol_type %in% c("float", "double")) {
        er_lik_num <- isTRUE(all.equal(
          as.numeric(t_2[[kol]]$as_vector()),
          as.numeric(t_1[[kol]]$as_vector()),
          tolerance = tol
        ))
        if (er_lik_num) {
          next
        }
      }
      return(TRUE)
    }
  }
  
  FALSE
}

#' Sjekk for endringer i kolonner, datatyper eller verdier mellom siste og nyeste versjon av en fil
#'
#' Funksjonen sjekker om det har skjedd noen endringer i rader/kolonner, datatyper, numeriske kolonne-summer eller verdier mellom den siste versjonerte filen og en ny fil direkte i Arrow C++.
#'
#' @param filsti En karakterstreng som representerer filstien til den nyeste versjonen av filen.
#' Funksjonen finner selv den siste versjonerte filen ved å bruke \code{\link{lag_versjonert_filsti}}.
#' @param versjon_1 Tekststreng som angir første versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"uversjonert"`.
#' @param versjon_2 Tekststreng som angir andre versjon i \code{\link{lag_versjonert_filsti}}. Standard er `"siste"`.
#'
#' @details
#' Funksjonen sammenligner to versjoner av en Parquet-fil (`versjon_1` og `versjon_2`) ved først å sjekke Parquet-footeren (\code{arrow::open_dataset()}) for antall rader, antall kolonner, kolonnenavn og Arrow-datatyper uten å lese hele filen over FUSE.
#' Deretter kopieres filene sekvensielt til lokal midlertidig fil før det utføres en hurtigsjekk på om filene er byte-identiske på disk (\code{tools::md5sum()}).
#' Dersom filene ikke er byte-identiske, leses de som Arrow-tabeller i C++ (\code{as_data_frame = FALSE}) uten å konvertere til R \code{data.frame} eller \code{sf}, og numeriske kolonne-summer samt kolonnevise verdier (\code{Equals()}, med numerisk toleranse \code{.Machine$double.eps^0.5} for flyttallskolonner) kontrolleres.
#' Hvis det oppdages en endring på noen av disse områdene, returnerer funksjonen `TRUE`. Hvis ingen endringer oppdages, returneres `FALSE`.
#'
#' @return Funksjonen returnerer en logisk verdi:
#' \itemize{
#'   \item `TRUE`: Hvis det har skjedd endringer i kolonnene, datatypene eller verdiene mellom den siste versjonerte filen og den nye filen.
#'   \item `FALSE`: Hvis det ikke er noen endringer i noen av disse områdene.
#' }
#'
#' @examples
#' \dontrun{
#' # Sjekk om det er noen endringer mellom siste versjon og ny fil
#' sjekk_endring("prosjekt/data.parquet")
#'
#'}
#' @export
sjekk_endring <- function(filsti,
                          versjon_1 = "uversjonert",
                          versjon_2 = "siste") {
  
  fil_1 <- lag_versjonert_filsti(filsti, versjon_1)
  fil_2 <- lag_versjonert_filsti(filsti, versjon_2)
  
  # Sjekk først Parquet-footer (rader, kolonner og skjema) uten å lese hele filen over FUSE
  ds_1 <- arrow::open_dataset(fil_1)
  ds_2 <- arrow::open_dataset(fil_2)
  
  if (!identical(dim(ds_1), dim(ds_2))) {
    print(glue::glue("Endring i rader og/eller kolonner: {filsti}"))
    return(TRUE)
  }
  
  kol_1 <- ds_1$schema$names
  kol_2 <- ds_2$schema$names
  if (length(kol_1) != length(kol_2) || !identical(sort(kol_1), sort(kol_2))) {
    print(glue::glue("Endring i rader og/eller kolonner: {filsti}"))
    return(TRUE)
  }
  
  typer_1 <- stats::setNames(
    vapply(kol_1, function(k) ds_1$schema$GetFieldByName(k)$type$ToString(), character(1)),
    kol_1
  )
  typer_2 <- stats::setNames(
    vapply(kol_1, function(k) ds_2$schema$GetFieldByName(k)$type$ToString(), character(1)),
    kol_1
  )
  if (!identical(typer_1, typer_2)) {
    print(glue::glue("Endring i datatyper: {filsti}"))
    return(TRUE)
  }
  
  # Kopier sekvensielt til lokal temp-fil før Arrow-innlesing for å unngå trege random-reads på GCS FUSE
  tmp_1 <- tempfile(pattern = "versjon_1_", fileext = ".parquet")
  tmp_2 <- tempfile(pattern = "versjon_2_", fileext = ".parquet")
  on.exit({
    unlink(c(tmp_1, tmp_2))
    if (exists("t_1", inherits = FALSE)) rm(t_1)
    if (exists("t_2", inherits = FALSE)) rm(t_2)
    gc(FALSE)
  })
  file.copy(from = fil_1, to = tmp_1, overwrite = TRUE)
  file.copy(from = fil_2, to = tmp_2, overwrite = TRUE)
  
  if (isTRUE(file.size(tmp_1) == file.size(tmp_2)) &&
      identical(unname(tools::md5sum(tmp_1)), unname(tools::md5sum(tmp_2)))) {
    return(FALSE)
  }
  
  t_1 <- arrow::read_parquet(tmp_1, as_data_frame = FALSE)
  t_2 <- arrow::read_parquet(tmp_2, as_data_frame = FALSE)
  
  num_typer <- c("int8", "int16", "int32", "int64", "uint8", "uint16", "uint32", "uint64", "float", "double")
  num_kol <- kol_1[typer_1 %in% num_typer]
  tol <- .Machine$double.eps^0.5
  
  for (kol in num_kol) {
    s_1 <- as.numeric(arrow::call_function("sum", t_1[[kol]])$as_vector())
    s_2 <- as.numeric(arrow::call_function("sum", t_2[[kol]])$as_vector())
    if (!isTRUE(all.equal(s_2, s_1, tolerance = tol))) {
      print(glue::glue("Endring i summen til numeriske kolonner for: {filsti}"))
      return(TRUE)
    }
  }
  
  if (!identical(kol_1, kol_2)) {
    print(glue::glue("Endring i verdier for: {filsti}"))
    return(TRUE)
  }
  
  for (kol in kol_1) {
    if (!t_1[[kol]]$Equals(t_2[[kol]])) {
      if (typer_1[[kol]] %in% c("float", "double")) {
        er_lik_num <- isTRUE(all.equal(
          as.numeric(t_2[[kol]]$as_vector()),
          as.numeric(t_1[[kol]]$as_vector()),
          tolerance = tol
        ))
        if (er_lik_num) {
          next
        }
      }
      print(glue::glue("Endring i verdier for: {filsti}"))
      return(TRUE)
    }
  }
  
  FALSE
}



#' Lag logg for versjonering
#'
#' Funksjonen oppdaterer en loggfil med informasjon om en ny kjøring der flere filstier blir versjonert. Den sjekker først om det allerede finnes
#' en logg, og hvis det ikke er noen endringer siden forrige kjøring, vil loggfilen ikke bli oppdatert.
#'
#' @param resultat En liste som inneholder resultatet av kjøringen fra \code{\link{versjoner_filer}}. Hver oppføring representerer filstiens oppdaterte versjon.
#' @param arbeidsmappe En karakterstreng som representerer banen til arbeidsmappen der loggfilen skal lagres.
#' @param logg_fil En karakterstreng som representerer navnet på loggfilen. Standard er `"versjonering_logg.json"`.
#'
#' @details
#' Funksjonen logger hver kjøring av \code{\link{versjoner_filer}} ved å sjekke om loggfilen allerede eksisterer. Hvis det er første gang loggfilen opprettes,
#' vil en ny logg bli laget. Hvis det allerede finnes en logg, vil funksjonen sjekke om resultatet av den nye kjøringen er
#' identisk med den siste kjøringen. Hvis ingen endringer er oppdaget (dvs. ingen oppdaterte versjoner av filene), vil loggen ikke bli oppdatert.
#' Hvis det er en forskjell i resultatene, vil funksjonen legge til en ny kjøring med en unik ID og tidsstempel.
#'
#' Objektet `resultat` fra \code{\link{versjoner_filer}} er en liste der hver filsti er oppdatert til å representere siste versjon.
#' Funksjonen skriver denne informasjonen til loggen hvis en endring oppdages.
#'
#' @return Returnerer den oppdaterte loggen som en liste. Hvis ingen endringer ble oppdaget, returnerer funksjonen uten å oppdatere loggen.
#'
#' @examples
#' \dontrun{
#' # Versjoner filstier og loggfør kjøringen
#' filstier <- c("data1.parquet", "data2.parquet")
#' resultat <- versjoner_filer(filstier)
#' logg <- logg_kjoring(resultat, arbeidsmappe = "prosjekt/logg")
#'
#' # Hvis ingen endringer siden forrige kjøring, blir loggfilen ikke oppdatert
#' logg <- logg_kjoring(resultat, arbeidsmappe = "prosjekt/logg")
#'
#'}
#' @seealso \code{\link{versjoner_filer}} for generering av resultatet.
#'
#' @export
logg_kjoring <- function(resultat,
                         logg_fil = "versjonering_logg.json",
                         arbeidsmappe,
                         periode,
                         eksterne_filer = NULL) {
  
  logg_filsti <- glue::glue("{arbeidsmappe}/{logg_fil}")
  
  # Sjekk om loggfilen allerede eksisterer
  if (file.exists(logg_filsti)) {
    # Les inn eksisterende logg
    logg <- jsonlite::fromJSON(logg_filsti)
    
    # Sjekk om loggen har minst én kjøring
    if (length(logg) > 0) {
      # Hent den siste oppføringen (siste kjøring)
      siste_kjoring <- logg[[length(logg)]]
      
      # Sjekk om den nye kjøringen er identisk med de siste versjonerte og eksterne filene
      identisk_egne <- identical(siste_kjoring$versjonerte_filer, resultat)
      identisk_eksterne <- identical(siste_kjoring$eksterne_filer, eksterne_filer)
      
      if (identisk_egne && identisk_eksterne) {
        cat("Ingenting har endret seg siden forrige kjøring. Loggen oppdateres ikke.\n")
        return(logg)
      }
    }
  } else {
    # Opprett en tom liste hvis loggfilen ikke finnes
    logg <- list()
  }
  
  # Finn antall kjøringer så langt (lengden på loggen)
  antall_kjoringer <- length(logg) + 1
  
  # Generer en unik ID for denne kjøringen (f.eks. R1, R2, ...)
  kjoring_id <- paste0("R", antall_kjoringer)
  
  # Få gjeldende dato og klokkeslett
  dato_tid <- Sys.time()
  
  # Lag en ny kjøring med 'kjoring_id' og 'dato_tid' som attributter
  ny_kjoring <- list(
    attributes = list(
      kjoring_id = kjoring_id,
      dato_tid = as.character(dato_tid),
      periode = periode
    ),
    versjonerte_filer = resultat
  )
  
  if (!is.null(eksterne_filer)) {
    ny_kjoring$eksterne_filer <- eksterne_filer
  }
  
  # Legg til den nye kjøringen i loggen
  logg[[kjoring_id]] <- ny_kjoring
  
  # Skriv oppdatert logg til JSON-fil
  jsonlite::write_json(logg, logg_filsti, pretty = TRUE, auto_unbox = TRUE)
  
  cat("Loggen er oppdatert for kjøring", kjoring_id, "\n")
  
  # Returner oppdatert logg
  return(logg)
}





#' Versjonere filer
#'
#' Funksjonen oppdaterer filstier for flere filer ved å lage en ny versjon av filene dersom det er oppdaget endringer,
#' eller returnerer stien til den siste versjonerte filen hvis ingen endringer er oppdaget.
#' Funksjonen logger også resultatene av kjøringen ved hjelp av \code{\link{logg_kjoring}}, som lagrer informasjon om
#' versjonerte filer og kjøringsattributter som `kjoring_id` og `dato_tid` i en egen loggfil.
#'
#' @param filstier En karaktervektor som inneholder navnene på filstier som skal versjoneres.
#' Funksjonen henter variabelverdiene fra `envir` (standard er det globale miljøet).
#' @param logg_fil Navnet på loggfilen der kjøringsinformasjon og versjonerte filer lagres. Standard er "versjonering_logg.json".
#' @param arbeidsmappe Stien til arbeidsmappen der loggfilen lagres.
#' @param periode En karakterstreng eller et heltall som spesifiserer tidsperioden for kjøringen (f.eks. "2025").
#' @param eksterne_filer Valgfri karaktervektor eller navngitt liste med eksterne filstier (eller variabelnavn i `envir`)
#' som brukes i kjøringen og skal loggføres i `versjonering_logg.json` uten at filene skrives på nytt.
#' @param slett_kilde Logisk verdi som angir om kildefilen (f.eks. en uversjonert arbeidsfil eller `_v0`-fil) skal slettes
#' etter versjonering. Standard er `FALSE`.
#' @param envir Miljøet der variabelnavnene i `filstier` (og eventuelt `eksterne_filer`) slås opp. Standard er `globalenv()`.
#'
#' @details
#' Funksjonen itererer over en liste med filstier og sjekker først om en versjonert fil allerede eksisterer. Hvis det ikke finnes
#' en versjonert fil opprettes versjon 1 (v1) automatisk ved direkte filkopiering (\code{file.copy(..., overwrite = FALSE)}, som bevarer både skjema og eventuell GeoParquet-metadata).
#' Dersom versjonerte filer allerede eksisterer sjekkes det om det har skjedd endringer
#' i kolonner, datatyper, numeriske summer eller verdier for hver fil (mot den siste versjonerte filen) ved hjelp av \code{\link{sjekk_endring}}. Hvis det er oppdaget endringer,
#' vil funksjonen opprette en ny versjon av filen med \code{file.copy()}. Hvis ingen endringer oppdages, returneres stien til den siste versjonerte filen.
#' Dersom `slett_kilde = TRUE`, slettes kildefilen (f.eks. en midlertidig `_v0`-fil) etter at versjoneringen er fullført.
#' Etter hver kjøring, oppdateres loggfilen med informasjon om hvilke versjoner av filene (inkludert eventuelle `eksterne_filer`) som har blitt brukt i kjøringen samt metadata om kjøringen
#' (`kjoring_id` og `dato_tid`) ved hjelp av \code{\link{logg_kjoring}}.
#'
#' @return En liste som inneholder filstiene til de siste versjonene av de versjonerte filene.
#'
#' @examples
#' \dontrun{
#' # Lag versjonerte filstier for en liste med filnavn
#' filstier <- c("filsti1", "filsti2")
#' versjoner_filer(filstier, arbeidsmappe = "prosjekt", periode = "2025")
#'
#'}
#' @export
versjoner_filer <- function(filstier,
                            logg_fil = "versjonering_logg.json",
                            arbeidsmappe,
                            periode,
                            eksterne_filer = NULL,
                            slett_kilde = FALSE,
                            envir = globalenv()) {
  
  # Lager liste med filstier
  filstier_liste <- stats::setNames(mget(filstier, envir = envir), filstier)
  
  # Håndter eventuelle eksterne filer (kun loggføring av versjon/filsti som brukes)
  eksterne_filer_liste <- NULL
  if (!is.null(eksterne_filer)) {
    if (is.character(eksterne_filer) && is.null(names(eksterne_filer)) &&
        all(vapply(eksterne_filer, exists, logical(1), envir = envir))) {
      eksterne_filer_liste <- stats::setNames(mget(eksterne_filer, envir = envir), eksterne_filer)
    } else {
      eksterne_filer_liste <- as.list(eksterne_filer)
      for (idx in seq_along(eksterne_filer_liste)) {
        val <- eksterne_filer_liste[[idx]]
        if (is.character(val) && length(val) == 1 && !file.exists(val) && exists(val, envir = envir)) {
          eksterne_filer_liste[[idx]] <- get(val, envir = envir)
        }
      }
      if (is.null(names(eksterne_filer_liste))) {
        names(eksterne_filer_liste) <- vapply(eksterne_filer_liste, function(x) {
          gsub(pattern = "_v\\d{1,}$", replacement = "", x = tools::file_path_sans_ext(basename(x)))
        }, character(1))
      }
    }
    
    eksterne_filer_liste <- purrr::map(eksterne_filer_liste, function(ext_sti) {
      if (file.exists(ext_sti)) {
        return(ext_sti)
      } else if (dir.exists(dirname(ext_sti))) {
        return(lag_versjonert_filsti(ext_sti, versjon = "siste"))
      } else {
        stop("Fant ikke ekstern fil: ", ext_sti, call. = FALSE)
      }
    })
  }
  
  skriv_ny_versjon <- function(filsti) {
    ny_filsti <- lag_versjonert_filsti(filsti, versjon = "ny")
    kopiert <- file.copy(from = filsti, to = ny_filsti, overwrite = FALSE)
    if (!isTRUE(kopiert)) {
      stop("Klarte ikke å opprette ny versjonert fil: ", ny_filsti)
    }
    lag_versjonert_filsti(filsti, versjon = "siste")
  }
  
  # Itererer over hver filsti
  updated_filstier <- purrr::map(filstier_liste, function(filsti) {
    ny_versjon_nr <- finn_versjon(lag_versjonert_filsti(filsti, versjon = "ny"))
    
    if (ny_versjon_nr == 1 || sjekk_endring(filsti = filsti)) {
      siste_filsti <- skriv_ny_versjon(filsti)
    } else {
      siste_filsti <- lag_versjonert_filsti(filsti, versjon = "siste")
    }
    
    if (isTRUE(slett_kilde) && filsti != siste_filsti && file.exists(filsti)) {
      file.remove(filsti)
    }
    
    return(siste_filsti)
  })
  
  # Beholder de originale navnene for filstiene
  names(updated_filstier) <- names(filstier_liste)
  
  logg_kjoring(resultat = updated_filstier,
               logg_fil = logg_fil,
               arbeidsmappe = arbeidsmappe,
               periode = as.character(periode),
               eksterne_filer = eksterne_filer_liste)
  
  return(updated_filstier)
}

#' Finn en release fra logg basert på ulike kriterier
#'
#' Funksjonen søker gjennom en loggfil for å finne en spesifikk release, siste release, alle releaser innenfor et datointervall, alle releaser for en gitt periode eller siste release innenfor en spesifisert periode.
#'
#' @param release En karakterstreng som spesifiserer hvilken release som skal hentes. Hvis `release = "siste"`, returneres den nyeste releasen basert på dato. Kombiner med `periode` for å hente den siste releasen innenfor en spesifikk periode.
#' @param dato En karakterstreng som spesifiserer en eksakt dato eller dato med tid (f.eks. "2023", `"2023-01-01"` eller `"2023-01-01 12:00:00"`).
#' Hvis bare dato oppgis, returneres alle releaser fra denne dagen.
#' @param dato_start En karakterstreng som spesifiserer startdato for et datointervall (f.eks. "2023", `"2023-01-01"`). Brukes sammen med `dato_slutt` for å hente releaser innenfor et intervall.
#' @param dato_slutt En karakterstreng som spesifiserer sluttdato for et datointervall (f.eks. "2023", `"2023-01-31"`). Brukes sammen med `dato_start`.
#' @param periode En karakterstreng som spesifiserer en tidsperiode (f.eks. "2023", `"2023-Q1"`). Hvis `release = "siste"` er angitt, returneres den nyeste releasen innenfor den spesifiserte perioden.
#' @param arbeidsmappe En karakterstreng som representerer banen til arbeidsmappen der loggfilen ligger.
#' @param logg_fil En karakterstreng som representerer navnet på loggfilen. Standard er `"versjonering_logg.json"`.
#'
#' @details
#' Funksjonen leser inn en loggfil i JSON-format og søker etter en release basert på de oppgitte kriteriene.
#' Du kan søke etter:
#' \itemize{
#'   \item Spesifikk release: Angi `release` for å hente en bestemt release.
#'   \item Nyeste release: Angi `release = "siste"` for å hente den siste basert på tidsstempelet.
#'   \item Nyeste release innenfor en spesifikk periode: Angi både `release = "siste"` og `periode` for å hente den nyeste releasen innenfor perioden.
#'   \item Spesifikk dato: Angi `dato` for å hente releaser som ble logget på en gitt dato.
#'   \item Dato-intervall: Angi både `dato_start` og `dato_slutt` for å hente releaser innenfor et bestemt tidsrom.
#' }
#'
#' Hvis flere kriterier er oppgitt (f.eks. både `release` og `dato`), vil `release`-kriteriet ha prioritet.
#'
#' @return Returnerer en liste over releaser som samsvarer med kriteriene, eller `NULL` hvis ingen releaser ble funnet eller hvis loggfilen ikke eksisterer.
#'
#' @examples
#' \dontrun{
#' # Finn siste release
#' finn_release(release = "siste", arbeidsmappe = "prosjekt")
#'
#' # Finn siste release i en spesifikk periode
#' finn_release(release = "siste", periode = "2021-Q1", arbeidsmappe = "prosjekt")
#'
#' # Finn en spesifikk release
#' finn_release(release = "R1", arbeidsmappe = "prosjekt")
#'
#' # Finn releaser fra en bestemt dato
#' finn_release(dato = "2023-01-01", arbeidsmappe = "prosjekt")
#'
#' # Finn releaser innenfor et datointervall
#' finn_release(dato_start = "2023-01-01", dato_slutt = "2023-01-31", arbeidsmappe = "prosjekt")
#'
#'}
#' @seealso \code{\link{logg_kjoring}} for å loggføre kjøringer i loggfilen.
#'
#' @export
finn_release <- function(release = NULL,
                         dato = NULL,
                         dato_start = NULL,
                         dato_slutt = NULL,
                         periode = NULL,
                         arbeidsmappe,
                         logg_fil = "versjonering_logg.json") {
  
  logg_filsti <- glue::glue("{arbeidsmappe}/{logg_fil}")
  
  # Sjekk om loggfilen eksisterer
  if (!file.exists(logg_filsti)) {
    warning("Loggfilen finnes ikke. Ingen versjonerte filer er registrert.")
    return(NULL)
  }
  
  logg <- jsonlite::fromJSON(logg_filsti)
  
  # Sjekk om loggfilen er tom eller ikke inneholder noen versjonerte filer
  if (length(logg) == 0) {
    warning("Ingen versjonerte filer funnet i loggfilen.")
    return(NULL)
  }
  
  resultat <- NULL
  
  # Søk etter spesifikk periode hvis oppgitt
  if (!is.null(periode)) {
    # Filtrer elementer der periode i attributes matcher perioden
    logg <- Filter(function(x) x$attributes$periode == periode, logg)
    
    # Hvis release også er "siste", finn den nyeste innenfor perioden
    if (!is.null(release) && release == "siste") {
      if (length(logg) > 0) {
        datoer <- sapply(logg, function(x) as.POSIXct(x$attributes$dato_tid))  # Hent alle dato_tid som POSIXct
        siste_indeks <- which.max(datoer)  # Finn indeksen til nyeste dato
        resultat <- logg[[siste_indeks]]  # Hent det nyeste elementet
      } else {
        warning("Ingen oppføringer funnet for den spesifiserte perioden.")
        return(NULL)
      }
      return(resultat)
    }
  }
  
  # Søk etter spesifikk release hvis oppgitt (dersom release != "siste" eller ingen periode)
  if (!is.null(release) && release != "siste") {
    resultat <- logg[[release]]
    return(resultat)
  }
  
  # Hvis release er "siste" uten periode, finn den nyeste uavhengig av periode
  if (!is.null(release) && release == "siste") {
    datoer <- sapply(logg, function(x) as.POSIXct(x$attributes$dato_tid))  # Hent alle dato_tid som POSIXct
    siste_indeks <- which.max(datoer)  # Finn indeksen til nyeste dato
    resultat <- logg[[siste_indeks]]  # Hent det nyeste elementet
    return(resultat)
  }
  
  # Søk etter en spesifikk dato (enten full dato_tid eller bare dato)
  if (!is.null(dato)){
    # Hvis bare dato (uten klokkeslett) er oppgitt
    if (nchar(dato) == 10) {  # Antar format "YYYY-MM-DD" er 10 tegn langt
      # Filtrer elementer som har dato_tid i attributes som starter med datoen
      resultat <- Filter(function(x) startsWith(x$attributes$dato_tid, dato), logg)
    } else {
      # Hvis både dato og klokkeslett er oppgitt, gjør eksakt sammenligning
      resultat <- Filter(function(x) x$attributes$dato_tid == dato, logg)
    }
  }
  
  # Søk etter datoer innenfor et intervall
  if (!is.null(dato_start) & !is.null(dato_slutt)) {
    # Hvis dato_start og dato_slutt er uten klokkeslett, sett default tidspunkter
    if (nchar(dato_start) == 10) {
      dato_start <- as.POSIXct(paste0(dato_start, " 00:00:00"))
    } else {
      dato_start <- as.POSIXct(dato_start)
    }
    
    if (nchar(dato_slutt) == 10) {
      dato_slutt <- as.POSIXct(paste0(dato_slutt, " 23:59:59"))
    } else {
      dato_slutt <- as.POSIXct(dato_slutt)
    }
    
    # Filtrer elementer der dato_tid i attributes er innenfor intervallet
    resultat <- Filter(function(x) {
      dato_tid <- as.POSIXct(x$attributes$dato_tid)
      return(dato_tid >= dato_start & dato_tid <= dato_slutt)
    }, logg)
  }
  
  return(resultat)
}
