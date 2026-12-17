
# Oppsett -----------------------------------------------------------------

## Lager midlertidig mappe med midlertidige testfiler ---------------------

test_dir <- paste0(tempdir(),
                   "/test-versjonering-",
                   format(Sys.time(), "%Y%m%d%H%M%S"),
                   "/")

dir.create(test_dir)

if (!dir.exists(test_dir)) stop("Kunne ikke lage testmappe.")

test_filer <- list(eldst       = paste0(test_dir, "test_fil_p2022_v1.txt"),
                   v2          = paste0(test_dir, "test_fil_p2022_v2.txt"),
                   v3          = paste0(test_dir, "test_fil_p2022_v4.txt"),
                   v4          = paste0(test_dir, "test_fil_p2022_v5.txt"),
                   v5          = paste0(test_dir, "test_fil_p2022_v6.txt"),
                   sist        = paste0(test_dir, "test_fil_p2022_v19.txt"),
                   uversjonert = paste0(test_dir, "test_fil_p2022.txt"))

### Husk å redigere `test_filer_ny` dersom du endrer `test_filer`.

test_filer_ny <- paste0(test_dir, "test_fil_p2022_v20.txt")

### Lager også andre filer for å simulere en arkivmappe som inneholder filer fra
### andre perioder, samt helt andre filer

ekstrafiler <- paste0(test_dir, c("test_fil_p2021_v1.txt",
                                  "test_fil_p2021_v2.txt",
                                  "test_fil_p2021_v3.txt",
                                  "test_fil_p2021_v4.txt",
                                  "test_fil_p2021_v5.txt",
                                  "test_fil_p2021_v6.txt",
                                  "test_fil_p2021_v11.txt",
                                  "test_fil_p2021.txt",
                                  "annen_fil_p2021_v1.txt",
                                  "annen_fil_p2021_v2.txt",
                                  "annen_fil_p2021_v3.txt",
                                  "annen_fil_p2021_v4.txt",
                                  "annen_fil_p2021_v5.txt",
                                  "annen_fil_p2021_v6.txt",
                                  "annen_fil_p2021_v11.txt",
                                  "fil_med_v.txt",
                                  "fil_med_versjon.txt",
                                  "fil_med_v1_gammel.txt",
                                  "fil_med_v1gml.txt",
                                  "annen_fil_p2021.txt"))

### Konstruerer også noen fil- og mappenavn som vi ikke kommer til å opprette,
### for å teste feilmeldinger samt oppretting av ikke-hittil-versjonerte filer.
### Vi bruker tempmappe-navnet for å være helt sikre på at disse
### filene/mappene ikke eksisterer når vi kjører testene.

ukjent_fil    <- paste0(test_dir, "ukjent_fil_p2022.txt")
ukjent_fil_ny <- paste0(test_dir, "ukjent_fil_p2022_v1.txt")

ukjent_mappe <- paste0(tempdir(),
                       "/test-versjonering-",
                       format(Sys.time(), "%Y%m%d%H%M%S_ikkelag"),
                       "/")

for (fil in c(test_filer, ekstrafiler)) {

  file.create(fil)

}

if(!all(vapply(c(test_filer, ekstrafiler), file.exists, logical(1)))) {

  stop("Kunne ikke lage testfiler.")

}

# Tester ------------------------------------------------------------------


test_that("lag_versjonert_filsti klarer å finne den siste versjonen", {

  # Finner vi den siste versjonen av en fil, uavhengig av hvilken versjon vi
  # angir som input (inkludert en fil uten versjonsstempel?)

  expect_true(all(vapply(test_filer,
                         lag_versjonert_filsti,
                         versjon = "siste",
                         character(1)) == test_filer$sist))

  # Får vi feilmelding dersom vi prøver å finne den siste versjonen til en fil
  # som ikke eksisterer?

  expect_error(lag_versjonert_filsti(ukjent_fil, versjon = "siste"))

})

test_that("lag_versjonert_filsti klarer å opprette en ny versjon", {

  # Klarer vi å lage en ny versjon, uavhengig av hvilken versjon vi angir som
  # input (inkludert en fil uten versjonsstempel?)

  expect_true(all(vapply(test_filer,
                         lag_versjonert_filsti,
                         versjon = "ny",
                         character(1)) == test_filer_ny))

  # Fungerer det å lage en versjon for en fil som ikke er versjonert enda?

  expect_equal(lag_versjonert_filsti(ukjent_fil,
                                     versjon = "ny"),
               ukjent_fil_ny)

})

test_that("finn_versjon fungerer", {

  expect_equal(finn_versjon("fil_v1.txt"), 1L)
  expect_equal(finn_versjon("fil_v99.txt"), 99L)
  expect_equal(finn_versjon("fil_v999.txt"), 999L)

  expect_equal(finn_versjon("/fiktiv/mappe/arkiv/fil_v1.txt"), 1L)
  expect_equal(finn_versjon("/fiktiv/mappe/arkiv/fil_v99.txt"), 99L)
  expect_equal(finn_versjon("/fiktiv/mappe/arkiv/fil_v999.txt"), 999L)

  expect_equal(finn_versjon("gs://fiktivt/team/arkiv/fil_v1.txt"), 1L)
  expect_equal(finn_versjon("gs://fiktivt/team/arkiv/fil_v99.txt"), 99L)
  expect_equal(finn_versjon("gs://fiktivt/team/arkiv/fil_v999.txt"), 999L)

  expect_error(finn_versjon("fil_uten_versjon.txt"))
  expect_error(finn_versjon("/fiktiv/mappe/arkiv/fil_uten_versjon.txt"))
  expect_error(finn_versjon("gs://fiktivt/team/arkiv/fil_uten_versjon.txt"))

})

test_that("versjoner_filer oppretter v1, beholder kildefil som default, hopper over uendret fil og lager v2 ved endring", {

  rask_dir <- file.path(test_dir, "rask_test")
  dir.create(rask_dir, recursive = TRUE)

  filsti <- file.path(rask_dir, "eksempel_p2025.parquet")
  df1 <- data.frame(
    id = c("a", "b", "c"),
    verdi = c(10.0, 20.5, 30.0),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(df1, filsti)

  env <- new.env(parent = emptyenv())
  env$eksempel_filsti <- filsti

  # 1. Første kjøring skal opprette _v1.parquet og beholde kildefilen (slett_kilde = FALSE som default)
  res1 <- versjoner_filer(
    filstier = "eksempel_filsti",
    arbeidsmappe = rask_dir,
    periode = 2025,
    envir = env
  )
  expect_equal(basename(res1$eksempel_filsti), "eksempel_p2025_v1.parquet")
  expect_true(file.exists(res1$eksempel_filsti))
  expect_true(file.exists(filsti))
  expect_false(sjekk_endring(filsti))

  # 2. Andre kjøring uten endring skal beholde _v1.parquet
  res2 <- versjoner_filer(
    filstier = "eksempel_filsti",
    arbeidsmappe = rask_dir,
    periode = 2025,
    envir = env
  )
  expect_equal(basename(res2$eksempel_filsti), "eksempel_p2025_v1.parquet")

  # 3. Endring i tekstverdi (samme dimensjon, datatype og numerisk sum) skal gi _v2.parquet
  df2 <- df1
  df2$id[2] <- "b_endret"
  arrow::write_parquet(df2, filsti)
  expect_true(sjekk_endring(filsti))

  res3 <- versjoner_filer(
    filstier = "eksempel_filsti",
    arbeidsmappe = rask_dir,
    periode = 2025,
    envir = env
  )
  expect_equal(basename(res3$eksempel_filsti), "eksempel_p2025_v2.parquet")
  expect_true(file.exists(res3$eksempel_filsti))

  # 4. Endring i radantall skal fanges opp
  df3 <- rbind(df2, data.frame(id = "d", verdi = 5.0, stringsAsFactors = FALSE))
  arrow::write_parquet(df3, filsti)
  expect_true(sjekk_endring(filsti))

})

test_that("versjoner_filer bevarer GeoParquet-metadata for sf-objekter", {

  sf_dir <- file.path(test_dir, "sf_test")
  dir.create(sf_dir, recursive = TRUE)

  sf_filsti <- file.path(sf_dir, "kart_p2025.parquet")
  pts <- sf::st_as_sf(
    data.frame(id = 1:2, x = c(260000, 270000), y = c(6650000, 6660000)),
    coords = c("x", "y"),
    crs = 25833
  )
  st_write_parquet(obj = pts, dsn = sf_filsti)

  env <- new.env(parent = emptyenv())
  env$sf_filsti <- sf_filsti

  res1 <- versjoner_filer(
    filstier = "sf_filsti",
    arbeidsmappe = sf_dir,
    periode = 2025,
    envir = env
  )
  expect_equal(basename(res1$sf_filsti), "kart_p2025_v1.parquet")
  expect_false(sjekk_endring(sf_filsti))

  # Sjekk at den versjonerte filen fortsatt kan leses som sf med GeoParquet-metadata
  pts_lest <- arrow::open_dataset(res1$sf_filsti) %>%
    read_sf_dataset()
  expect_s3_class(pts_lest, "sf")
  expect_equal(nrow(pts_lest), 2L)

})

test_that("v0 slettes når slett_kilde = TRUE og eksterne_filer logges i versjoner_filer", {

  v0_dir <- file.path(test_dir, "v0_test")
  dir.create(v0_dir, recursive = TRUE)

  # Opprett en ekstern fil
  ekstern_sti <- file.path(v0_dir, "ekstern_inndata_v1.parquet")
  arrow::write_parquet(data.frame(id = 1:3, x = c(10, 20, 30)), ekstern_sti)

  # Opprett v0-filsti med lag_versjonert_filsti(..., versjon = "v0")
  min_fil_v0 <- lag_versjonert_filsti(file.path(v0_dir, "egen_utdata.parquet"), versjon = "v0")
  expect_equal(basename(min_fil_v0), "egen_utdata_v0.parquet")

  arrow::write_parquet(data.frame(id = 1:3, verdi = c(1, 2, 3)), min_fil_v0)
  expect_true(file.exists(min_fil_v0))

  assign("min_fil_v0", min_fil_v0, envir = globalenv())
  on.exit(rm("min_fil_v0", envir = globalenv()), add = TRUE)

  res1 <- versjoner_filer(
    filstier = "min_fil_v0",
    arbeidsmappe = v0_dir,
    periode = "2026",
    eksterne_filer = c(ekstern_inndata = ekstern_sti),
    slett_kilde = TRUE
  )

  # v1 skal være opprettet og v0 skal være slettet
  expect_equal(basename(res1$min_fil_v0), "egen_utdata_v1.parquet")
  expect_true(file.exists(res1$min_fil_v0))
  expect_false(file.exists(min_fil_v0))

  # Loggfilen skal inneholde både versjonerte_filer og eksterne_filer
  logg <- jsonlite::fromJSON(file.path(v0_dir, "versjonering_logg.json"))
  expect_equal(logg$R1$versjonerte_filer$min_fil_v0, res1$min_fil_v0)
  expect_equal(logg$R1$eksterne_filer$ekstern_inndata, ekstern_sti)

  # Ny kjøring med ny v0 som har endrede verdier -> oppretter v2 og sletter v0
  arrow::write_parquet(data.frame(id = 1:3, verdi = c(1, 2, 99)), min_fil_v0)
  res2 <- versjoner_filer(
    filstier = "min_fil_v0",
    arbeidsmappe = v0_dir,
    periode = "2026",
    eksterne_filer = c(ekstern_inndata = ekstern_sti),
    slett_kilde = TRUE
  )
  expect_equal(basename(res2$min_fil_v0), "egen_utdata_v2.parquet")
  expect_true(file.exists(res2$min_fil_v0))
  expect_false(file.exists(min_fil_v0))

})

# Rydding -----------------------------------------------------------------

## Sletter testmappe ------------------------------------------------------

unlink(test_dir, recursive = TRUE)
