update_Baan <- function(commit_msg = "Update package") {
  # Laad benodigde packages
  library(devtools)
  library(usethis)

  # 0️⃣ Automatisch patch-versie verhogen (0.1.0 → 0.1.1)
  usethis::use_version("patch")  # opties: "patch", "minor", "major"

  # 1️⃣ Documentatie genereren (man/ en NAMESPACE)
  document()

  # 2️⃣ Voeg alle gewijzigde bestanden toe
  system("git add -A")

  # 3️⃣ Commit met opgegeven bericht
  system(paste0('git commit -m "', commit_msg, '"'))

  # 4️⃣ Push naar GitHub
  system("git push origin main")

  # 5️⃣ Haal nieuwe versie op en bericht tonen
  new_version <- packageDescription("Baan")$Version
  message("✅ Package updated, pushed to GitHub, new version: ", new_version)
}
