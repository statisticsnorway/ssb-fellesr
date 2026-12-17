# -*- coding: utf-8 -*-
# # Test av endringer i ssb-fellesr (siden `main`)
#
# Dette skriptet tester alle endringer gjort på `fix_issue_deprecated`-branchen
# sammenlignet med `main`, ved å lese inn funksjonene direkte med `source()`
# (uten `fellesr::`):
# 1. `dynarev_uttrekk()` (`R/dynarev_uttrekk.R`) – dublettsjekk-tekst og SFU-støtte
# 2. `statbank_*()` (`R/DAPLA_statbank.R`) – feilhåndtering, tidsvalidering og datokontroll
# 3. Versjonering (`R/versjonering.R`) – `_v0`, Arrow C++-sjekker, `slett_kilde` og `eksterne_filer`
# 4. `gcs_bucket()` (`R/DAPLA_funcs.R`) – deprecation-advarsel

# ## 0. Oppsett og `source()` av funksjoner

# +
fellesr_repo <- if (dir.exists("/home/onyxia/work/ssb-fellesr/R")) {
  "/home/onyxia/work/ssb-fellesr"
} else if (dir.exists("R") && file.exists("R/dynarev_uttrekk.R")) {
  getwd()
} else {
  "~/ssb-fellesr" # Juster stien dersom repoet ligger et annet sted i prodsonen
}

source(file.path(fellesr_repo, "R/utils-pipe.R"))
source(file.path(fellesr_repo, "R/dynarev_uttrekk.R"))
source(file.path(fellesr_repo, "R/DAPLA_statbank.R"))
source(file.path(fellesr_repo, "R/versjonering.R"))
source(file.path(fellesr_repo, "R/DAPLA_funcs.R"))
# -

# ## 1. Test av `dynarev_uttrekk()` (kjøres i prodsonen mot Oracle DB1P)
#
# Juster gjerne `delreg_test` og `skjema_test` til et aktuelt delregister/skjema.

# +
delreg_test <- 2421
skjema_test <- "HELSE41"

# Koble til Oracle én gang slik at man slipper å skrive passord for hvert kall
con <- dynarev_uttrekk(con_ask = "con")

# 1a. Standard dublettsjekk etter ENHETS_ID
res_dub_enhet <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  dublettsjekk = TRUE,
  con_ask = FALSE
)
str(res_dub_enhet, max.level = 1)

# 1b. Dublettsjekk med én egenvalgt variabel (skal vise variabelnavnet og verdier i print)
res_dub_en_var <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  dublettsjekk = c("ENHETS_TYPE"),
  con_ask = FALSE
)

# 1c. Dublettsjekk med flere egenvalgte variabler (skal vise variabelnavnene + ENHETS_ID i print)
res_dub_flere_var <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  dublettsjekk = c("DELREG_NR", "ENHETS_TYPE"),
  con_ask = FALSE
)

# 1d. Dublettsjekk kombinert med SFU-kolonner og skjema_sfu_merge = TRUE
# Sjekker at SFU-kolonnene ("NAVN", "ORGNR") blir med i output-datasettet [[1]]
res_dub_sfu_merge <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  sfu_cols = c("NAVN", "ORGNR"),
  skjema_sfu_merge = TRUE,
  dublettsjekk = TRUE,
  con_ask = FALSE
)
stopifnot(all(c("NAVN", "ORGNR") %in% names(res_dub_sfu_merge[[1]])))
cat("OK: SFU-kolonner er med i res_dub_sfu_merge[[1]]\n")

# 1e. Dublettsjekk kombinert med SFU-kolonner og skjema_sfu_merge = FALSE
# Sjekker at listen inneholder 3 elementer: [1] skjema, [2] dubletter, [3] SFU
res_dub_sfu_separat <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  sfu_cols = c("NAVN", "ORGNR"),
  skjema_sfu_merge = FALSE,
  dublettsjekk = TRUE,
  con_ask = FALSE
)
stopifnot(length(res_dub_sfu_separat) == 3)
stopifnot(all(c("NAVN", "ORGNR") %in% names(res_dub_sfu_separat[[3]])))
cat("OK: SFU-datasett ligger som element [[3]] når skjema_sfu_merge = FALSE\n")

# 1f. Dublettsjekk der en SFU-kolonne brukes som dublettvariabel
res_dub_paa_sfu_var <- dynarev_uttrekk(
  delregnr = delreg_test,
  skjema = skjema_test,
  sfu_cols = c("NAVN", "ORGNR", "KOMM_NR"),
  skjema_sfu_merge = TRUE,
  dublettsjekk = c("KOMM_NR"),
  con_ask = FALSE
)
print(res_dub_paa_sfu_var[[2]])
# -

# ## 2. Test av Statbank-funksjoner (`R/DAPLA_statbank.R`)
#
# Tester forbedret feilhåndtering i `statbank_uttaksbeskrivelse()`,
# sjekk av tom tabell og tidsformat i `statbank_validering()`,
# og datokontroll i `statbank_lasting()`.

# +
tabell_id_test <- "13772"   # Juster til en tabell lastebrukeren har tilgang til
laste_bruker_test <- "LAST330" # Juster til riktig lastebruker

# 2a. Krypter passord én gang for påfølgende tester
kryptert_pw <- statbank_encrypt_request(laste_bruker = laste_bruker_test)

# 2b. Hent gyldig uttaksbeskrivelse
uttak <- statbank_uttaksbeskrivelse(
  tabell_id = tabell_id_test,
  laste_bruker = laste_bruker_test,
  ask = FALSE,
  username_encryptedpassword = kryptert_pw
)
cat("Hentet uttaksbeskrivelse for tabell:", uttak$TabellId, "\n")

# 2c. Test feilmelding ved ugyldig tabell_id (skal gi tydelig stop()-melding om tom uttaksbeskrivelse)
tryCatch(
  statbank_uttaksbeskrivelse(
    tabell_id = "99999",
    laste_bruker = laste_bruker_test,
    ask = FALSE,
    username_encryptedpassword = kryptert_pw
  ),
  error = function(e) cat("Forventet feil ved ugyldig tabell_id:\n ", conditionMessage(e), "\n")
)

# 2d. Test feilmelding ved feil passord (skal gi tydelig stop()-melding om feil brukernavn/passord)
tryCatch(
  statbank_uttaksbeskrivelse(
    tabell_id = tabell_id_test,
    laste_bruker = laste_bruker_test,
    ask = FALSE,
    username_encryptedpassword = openssl::base64_encode(paste0(laste_bruker_test, ":feil_passord"))
  ),
  error = function(e) cat("Forventet feil ved feil passord:\n ", conditionMessage(e), "\n")
)

# 2e. Test statbank_validering() på tom data.frame (0 rader)
tryCatch(
  statbank_validering(
    data = data.frame(),
    tabell_id = tabell_id_test,
    laste_bruker = laste_bruker_test,
    ask = FALSE,
    username_encryptedpassword = kryptert_pw
  ),
  error = function(e) cat("Forventet feil ved 0 rader:\n ", conditionMessage(e), "\n")
)

# 2f. Test statbank_validering() med ugyldig tidsformat basert på eksempel_linje
eksempel_rad <- strsplit(as.character(uttak$deltabller$eksempel_linje[1]), ";")[[1]]
test_df_ugyldig_tid <- as.data.frame(as.list(eksempel_rad), stringsAsFactors = FALSE)
# Setter tidskolonne (som har Kodeliste_id == "-") til en ugyldig verdi
variabler_df <- data.frame(uttak$deltabller$variabler[1])
tid_pos <- which(variabler_df$Kodeliste_id == "-")
if (length(tid_pos) > 0) {
  test_df_ugyldig_tid[[tid_pos[1]]] <- "UGYLDIG_TID"
  validering_res <- statbank_validering(
    data = test_df_ugyldig_tid,
    tabell_id = tabell_id_test,
    laste_bruker = laste_bruker_test,
    ask = FALSE,
    username_encryptedpassword = kryptert_pw
  )
  print(validering_res)
}

# 2g. Test datokontroll i statbank_lasting() (stopper før nettverkskall)
tryCatch(
  statbank_lasting(
    lastefil = test_df_ugyldig_tid,
    tabell_id = tabell_id_test,
    laste_bruker = laste_bruker_test,
    publiseringsdato = "2020-01-01"
  ),
  error = function(e) cat("Forventet feil ved publiseringsdato tilbake i tid:\n ", conditionMessage(e), "\n")
)

tryCatch(
  statbank_lasting(
    lastefil = test_df_ugyldig_tid,
    tabell_id = tabell_id_test,
    laste_bruker = laste_bruker_test,
    publiseringsdato = "31-12-2099"
  ),
  error = function(e) cat("Forventet feil ved feil datoformat:\n ", conditionMessage(e), "\n")
)
# -

# ## 3. Test av versjonering (`R/versjonering.R`)
#
# Tester `_v0`-støtte, Arrow C++-sjekker (`sjekk_endring*`), `slett_kilde = TRUE`
# og `eksterne_filer` i en midlertidig mappe.

# +
test_dir <- file.path(tempdir(), "test_fellesr_versjonering")
unlink(test_dir, recursive = TRUE)
dir.create(test_dir, recursive = TRUE)

# 3a. Opprett _v0-arbeidsfil og en ekstern kildefil
arbeidsfil <- lag_versjonert_filsti(file.path(test_dir, "test_tabell_p2025.parquet"), versjon = "v0")
ekstern_fil <- file.path(test_dir, "ekstern_inndata_p2025_v2.parquet")

df_1 <- data.frame(id = c("01", "02", "03"), antall = c(10, 20, 30), andel = c(0.1, 0.2, 0.7))
arrow::write_parquet(df_1, arbeidsfil)
arrow::write_parquet(df_1, ekstern_fil)

# 3b. Første versjonering: _v0 -> _v1, med sletting av _v0 og logging av ekstern fil
res_v1 <- versjoner_filer(
  filstier = "arbeidsfil",
  arbeidsmappe = test_dir,
  periode = 2025,
  eksterne_filer = c(inndata = ekstern_fil),
  slett_kilde = TRUE
)
stopifnot(grepl("_v1\\.parquet$", res_v1$arbeidsfil))
stopifnot(!file.exists(arbeidsfil))
cat("OK: Opprettet v1 og slettet _v0-filen:", res_v1$arbeidsfil, "\n")

# 3c. Ny kjøring med identiske data: skal beholde v1 og ikke oppdatere loggen
arrow::write_parquet(df_1, arbeidsfil)
res_uaendret <- versjoner_filer(
  filstier = "arbeidsfil",
  arbeidsmappe = test_dir,
  periode = 2025,
  eksterne_filer = c(inndata = ekstern_fil),
  slett_kilde = TRUE
)
stopifnot(identical(res_v1$arbeidsfil, res_uaendret$arbeidsfil))
cat("OK: Identisk fil ga ingen ny versjon.\n")

# 3d. Ny kjøring med endret verdi: skal detektere endring og opprette _v2
df_2 <- df_1
df_2$antall[1] <- 99
arrow::write_parquet(df_2, arbeidsfil)
stopifnot(isTRUE(sjekk_endring_sum(arbeidsfil)))
stopifnot(isTRUE(sjekk_endring_verdier(arbeidsfil)))
stopifnot(isFALSE(sjekk_endring_datatype(arbeidsfil)))

res_v2 <- versjoner_filer(
  filstier = "arbeidsfil",
  arbeidsmappe = test_dir,
  periode = 2025,
  eksterne_filer = c(inndata = ekstern_fil),
  slett_kilde = TRUE
)
stopifnot(grepl("_v2\\.parquet$", res_v2$arbeidsfil))
cat("OK: Endret verdi opprettet v2:", res_v2$arbeidsfil, "\n")

# Vis innholdet i versjonering_logg.json
cat(readLines(file.path(test_dir, "versjonering_logg.json")), sep = "\n")
unlink(test_dir, recursive = TRUE)
# -

# ## 4. Test av deprecated `gcs_bucket()` (`R/DAPLA_funcs.R`)

# +
tryCatch(
  gcs_bucket("ssb-prod-dapla-felles-data-delt"),
  warning = function(w) cat("Forventet deprecation-advarsel fra gcs_bucket():\n ", conditionMessage(w), "\n"),
  error = function(e) cat("Kall stoppet etter advarsel:\n ", conditionMessage(e), "\n")
)
# -
