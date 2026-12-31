## 66_export_alert_candidates.R — Exporte un fichier COMPACT pour le routeur cloud (GitHub Actions).
## A lancer sur le PC apres le pipeline. Sortie : data/alerting/alert_candidates.csv (sans resume : metadonnees bibliographiques seulement).
## Filtre : evidence IA explicite + perimetre Core + publies depuis N jours (defaut 120). Le routeur applique ensuite ses propres regles.
root <- Sys.getenv("PREIS_ROOT", unset = getwd()); N <- as.numeric(Sys.getenv("PREIS_CAND_DAYS", "120"))
x <- read.csv(file.path(root, "data/enriched/ai/ai_tracker_final.csv"), stringsAsFactors = FALSE, colClasses = "character", na.strings = "", encoding = "UTF-8")
names(x) <- sub("^(﻿|ï»¿)", "", names(x)); x[is.na(x)] <- ""
d <- suppressWarnings(as.Date(substr(x$publication_date, 1, 10)))
keep <- x$ai_method_evidence == "explicit" & x$ph_scope_tier == "Core" & !is.na(d) & d >= Sys.Date() - N & d <= Sys.Date() + 1
## [AUDIT 2026-12-31] Meta-recherche = etude DE la litterature (bibliometrie, cartographie, topic modeling de publications) :
## ce n'est pas une application d'IA a la surveillance. Exclue des candidats d'alerte (elle RESTE dans le tracker) et
## journalisee dans data/outputs/ai/alerting/alert_exclusion_log.csv. Regle prudente (cf. marqueurs forts / faibles ci-dessous). Les revues systematiques / scoping reviews d'applications ne sont PAS exclues.
## Marqueurs forts (bibliometrie) : suffisent seuls. Marqueurs faibles (cartographie, topic modeling) : exigent que la LITTERATURE
## soit l'objet etudie, c.-a-d. un terme de litterature dans le TITRE (evite d'exclure le topic modeling de tweets, d'articles de presse, etc.).
strong_pat <- "bibliometric|scientometric|co-?citation|citation analysis|meta-?research"
weak_pat   <- "computational mapping|topic model\\w*|mapping (?:of )?the (?:literature|research)|literature (?:mapping|landscape)|research landscape"
lit_title  <- "literature|publications|academic (?:papers|articles|research)|scientific (?:papers|articles|output)|research trends|research output"
txt_m  <- tolower(paste(x$title, if ("abstract" %in% names(x)) x$abstract else ""))
ttl_m  <- tolower(x$title)
is_meta <- grepl(strong_pat, txt_m, perl = TRUE) | (grepl(weak_pat, txt_m, perl = TRUE) & grepl(lit_title, ttl_m, perl = TRUE))
excl <- x[keep & is_meta, intersect(c("record_id", "doi", "title", "publication_date", "source"), names(x)), drop = FALSE]
keep <- keep & !is_meta
if (nrow(excl) > 0) {
  excl$exclusion_rule <- "meta_research_literature_mapping"; excl$run_date <- as.character(Sys.Date())
  ld <- file.path(root, "data/outputs/ai/alerting"); dir.create(ld, recursive = TRUE, showWarnings = FALSE)
  lf <- file.path(ld, "alert_exclusion_log.csv")
  if (file.exists(lf)) { old <- read.csv(lf, stringsAsFactors = FALSE, colClasses = "character"); excl <- unique(rbind(old[, names(excl), drop = FALSE], excl)) }
  write.csv(excl, lf, row.names = FALSE, fileEncoding = "UTF-8")
  cat("alert_exclusion_log.csv :", nrow(excl), "ligne(s) cumulees\n")
}
drop <- intersect(c("abstract","abstract_clean","text_for_classification","full_text","text_all"), names(x))
big <- names(x)[vapply(x, function(v) max(nchar(v, allowNA = TRUE, keepNA = FALSE), 0L, na.rm = TRUE) > 1500, logical(1))]
drop <- union(drop, big)
y <- x[keep, setdiff(names(x), drop), drop = FALSE]
dir.create(file.path(root, "data/alerting"), recursive = TRUE, showWarnings = FALSE)
write.csv(y, file.path(root, "data/alerting/alert_candidates.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat("alert_candidates.csv :", nrow(y), "lignes,", ncol(y), "colonnes,", round(file.size(file.path(root, "data/alerting/alert_candidates.csv"))/1e6, 2), "Mo\n")
