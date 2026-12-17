#!/bin/bash
set -euo pipefail

# Dette skriptet gjør følgende:
# [x] 1. Øker ImageMagicks disk-grense (for store TIFF-filer)
# [x] 2. Oppretter fast mappe for DuckDB (~/.duckdb) og setter DUCKDB_R_HOME
# [x] 3. Installerer pakkene i renv-miljøet i det angitte repoet
# [x] 4. Setter working-directory til det angitte repoet (både RStudio og Jupyter)
# [x] 5. Aktiverer renv-miljøet og åpner .Rproj automatisk i RStudio via .Rprofile

REPO_NAME=$(basename "${GIT_REPOSITORY}" .git)
PROJECT_DIR="$HOME/work/$REPO_NAME"
RPROFILE_FILE="$PROJECT_DIR/.Rprofile"
RPROJ_FILE="$PROJECT_DIR/$REPO_NAME.Rproj"

export REPO_NAME PROJECT_DIR RPROFILE_FILE RPROJ_FILE

# -- ImageMagick ----------------------------------------------------------
# ImageMagick kan ha en lav grense for hvor mye diskplass som kan brukes
# til pixel-cache. Dette kan føre til:
#
#   cache resources exhausted ... @ error/cache.c/OpenPixelCache
#
# ved innlesing av store TIFF-filer.
#
# Finn ImageMagicks policy.xml og øk disk-grensen til 10 GiB.
setup_imagemagick() {
  local IM_DISK_LIMIT="10GiB"
  local IM_POLICY
  IM_POLICY=$(find /etc \
    -type f \
    -path "*/ImageMagick-*/policy.xml" \
    -print -quit 2>/dev/null || true)

  if [ -n "$IM_POLICY" ] && [ -f "$IM_POLICY" ]; then
    echo "Fant ImageMagick-policy: $IM_POLICY"
    if [ -w "$IM_POLICY" ]; then
      sed -i -E \
        "s#(<policy[^>]*domain=\"resource\"[^>]*name=\"disk\"[^>]*value=\")[^\"]+(\"[^>]*/>)#\1${IM_DISK_LIMIT}\2#" \
        "$IM_POLICY"
    else
      echo "Har ikke skriverettigheter til $IM_POLICY – hopper over endring av ImageMagick disk-policy."
    fi
  else
    echo "Fant ingen ImageMagick policy.xml under /etc."
  fi
}

# -- Oppdater .Rprofile for både RStudio og Jupyter -----------------------
ensure_rprofile() {
  mkdir -p "$PROJECT_DIR"
  touch "$RPROFILE_FILE"

  # Legg til blokk kun én gang
  if ! grep -q "## AUTO: RStudio/Jupyter init" "$RPROFILE_FILE" 2>/dev/null; then
    cat << 'RPROFILE' >> "$RPROFILE_FILE"

## AUTO: RStudio/Jupyter init ----
local_is_rstudio <- identical(Sys.getenv("RSTUDIO"), "1")
local_is_jupyter <- nzchar(Sys.getenv("JPY_PARENT_PID")) || nzchar(Sys.getenv("JUPYTERHUB_USER")) ||
                    !local_is_rstudio

# Sikre at ~/.duckdb finnes slik at duckdb/duckplyr ikke spør om å opprette mappen
local_duckdb_home <- path.expand("~/.duckdb")
if (!dir.exists(local_duckdb_home)) {
  try(dir.create(local_duckdb_home, recursive = TRUE, showWarnings = FALSE), silent = TRUE)
}
if (!nzchar(Sys.getenv("DUCKDB_R_HOME"))) {
  Sys.setenv(DUCKDB_R_HOME = local_duckdb_home)
}

# I Jupyter/ren R: setwd til prosjektkatalogen (kun hvis vi ikke allerede er der)
if (!local_is_rstudio) {
  proj <- tryCatch(normalizePath("{{PROJECT_DIR}}", mustWork = FALSE), error = function(e) NULL)
  if (!is.null(proj) && dir.exists(proj)) {
    cur <- tryCatch(normalizePath(getwd(), mustWork = FALSE), error = function(e) NULL)
    if (!identical(cur, proj)) {
      try(setwd(proj), silent = TRUE)
    }
  }
}

local_proj_dir <- normalizePath(".", mustWork = FALSE)
local_has_renv <- file.exists(file.path(local_proj_dir, "renv.lock")) ||
                  dir.exists(file.path(local_proj_dir, "renv"))
local_rproj    <- list.files(local_proj_dir, pattern = "[.]Rproj$", full.names = TRUE)

# Aktiver renv hvis tilgjengelig
if (local_has_renv) {
  try({
    if (!"renv" %in% rownames(installed.packages())) install.packages("renv", repos = Sys.getenv("RENV_CONFIG_REPOS_OVERRIDE"))
    renv::activate()
  }, silent = TRUE)
}

# Åpne RStudio-prosjekt automatisk (kun i RStudio dersom .Rproj finnes)
if (interactive() && local_is_rstudio && file.exists("{{RPROJ_FILE}}")) {
  if (!identical(getOption("auto_open_rproj_done"), TRUE)) {
    options(auto_open_rproj_done = TRUE)
    repo <- tryCatch(normalizePath(dirname("{{RPROJ_FILE}}"), mustWork = FALSE), error = function(e) NULL)
    if (requireNamespace("rstudioapi", quietly = TRUE) &&
        requireNamespace("later", quietly = TRUE) &&
        !is.null(repo)) {
      later::later(function() {
        if (rstudioapi::isAvailable()) {
          cur <- tryCatch(rstudioapi::getActiveProject(), error = function(e) NULL)
          cur_norm <- tryCatch(normalizePath(cur, mustWork = FALSE), error = function(e) NULL)
          if (!identical(cur_norm, repo)) {
            try(rstudioapi::openProject(repo, newSession = FALSE), silent = TRUE)
          }
        }
      }, delay = 0.5)
    }
  }
}
## END AUTO ---------------------------------------------------------------

RPROFILE
    # Fyll inn faktiske stier
    sed -i "s|{{PROJECT_DIR}}|$PROJECT_DIR|g" "$RPROFILE_FILE"
    sed -i "s|{{RPROJ_FILE}}|$RPROJ_FILE|g" "$RPROFILE_FILE"
  fi

  echo ".Rprofile oppdatert i $PROJECT_DIR"
}

# -- DuckDB & .Renviron ---------------------------------------------------
setup_renviron() {
  # Bruk en fast mappe for DuckDB extensions og secrets.
  # Dette hindrer DuckDB i å spørre om ~/.duckdb skal opprettes
  # ved hver oppstart av en ny tjeneste.
  local DUCKDB_HOME="$HOME/.duckdb"
  mkdir -p "$DUCKDB_HOME"

  {
    echo "RENV_CONFIG_REPOS_OVERRIDE=${CRAN:-https://cran.r-project.org}"
    [ -n "${GIT_PERSONAL_ACCESS_TOKEN:-}" ] && echo "GITHUB_PAT=$GIT_PERSONAL_ACCESS_TOKEN"
    echo "DUCKDB_R_HOME=$DUCKDB_HOME"
  } > "$HOME/.Renviron"
}

# -- renv restore (med rensing av ukjent kilde) ---------------------------
renv_restore() {
  cd "$PROJECT_DIR" || { echo "Kunne ikke cd til $PROJECT_DIR"; exit 1; }

  local EXTRA_PKGS="c('rstudioapi', 'later')"
  if command -v jupyter-lab >/dev/null 2>&1 || command -v jupyter >/dev/null 2>&1; then
    EXTRA_PKGS="c('rstudioapi', 'later', 'IRkernel')"
  fi

  if [ -f "renv.lock" ]; then
    ORIG_BAK="$HOME/renv.lock.orig"
    CLEAN_BAK="$HOME/renv.lock.cleaned"

    # 1) Backup av original
    cp -p renv.lock "$ORIG_BAK"

    # 2) Lag renset versjon og lagre som egen backup
    jq '.Packages |= with_entries(select(.value.Source != "unknown"))' renv.lock > "$CLEAN_BAK"
    if ! jq empty "$CLEAN_BAK" >/dev/null 2>&1; then
      echo "Ugyldig renset renv.lock ($CLEAN_BAK)"
      exit 1
    fi

    # 3) Bytt midlertidig til renset for restore
    mv renv.lock renv.lock._orig_in_use
    cp -p "$CLEAN_BAK" renv.lock

    echo "Kjører restore med renset renv.lock ..."
    Rscript -e "renv::activate();
                renv::restore(prompt = FALSE, repos = Sys.getenv('RENV_CONFIG_REPOS_OVERRIDE'));
                renv::install(${EXTRA_PKGS},
                              repos = Sys.getenv('RENV_CONFIG_REPOS_OVERRIDE'),
                              prompt = FALSE, lock = TRUE)" \
      > "$HOME/renv-startup.log" 2>&1 || true

    # 4) Legg tilbake original renv.lock
    mv -f renv.lock._orig_in_use renv.lock
    rm -f "$ORIG_BAK"
  else
    echo "Fant ikke renv.lock i $(pwd) – kjører restore uten rensing."
    Rscript -e "renv::activate();
                renv::restore(prompt = FALSE, repos = Sys.getenv('RENV_CONFIG_REPOS_OVERRIDE'));
                renv::install(${EXTRA_PKGS},
                              repos = Sys.getenv('RENV_CONFIG_REPOS_OVERRIDE'),
                              prompt = FALSE, lock = TRUE)" \
      > "$HOME/renv-startup.log" 2>&1 || true
  fi

  cd - >/dev/null
}

# -- Sett RStudios working-dir hvis RStudio finnes ------------------------
maybe_set_rstudio_workdir() {
  local CONF="/etc/rstudio/rsession.conf"
  if [ -f "$CONF" ] && [ -w "$CONF" ]; then
    local tmp
    tmp="$(mktemp)"
    grep -v '^session-default-working-dir=' "$CONF" > "$tmp" || true
    echo "session-default-working-dir=$PROJECT_DIR" >> "$tmp"
    cat "$tmp" > "$CONF"
    rm -f "$tmp"
  fi
}

# -- Kjør -----------------------------------------------------------------
setup_imagemagick

# I RStudio kjører onyxia-init.sh som root, mens i Jupyter kjører det som onyxia.
# Brukeroppsett (.Rprofile, .duckdb, .Renviron, renv) skal alltid kjøre som onyxia.
if [ "$(id -u)" -eq 0 ]; then
  su "${USERNAME:-onyxia}" -s /bin/bash -c "$(declare -f ensure_rprofile setup_renviron renv_restore); ensure_rprofile; setup_renviron; renv_restore"
else
  ensure_rprofile
  setup_renviron
  renv_restore
fi

maybe_set_rstudio_workdir

echo "Init ferdig. renv blir aktivert via .Rprofile. I RStudio åpnes .Rproj automatisk; i Jupyter/IRkernel settes working directory til prosjektet."
