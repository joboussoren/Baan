update_Baan <- function(commit_msg = "Update package") {
  # Laad packages
  library(devtools)
  library(usethis)

  # 1️⃣ Documentatie genereren
  document()

  # 2️⃣ Alle wijzigingen toevoegen
  system("git add -A")

  # 3️⃣ Commit met bericht
  system(paste0('git commit -m "', commit_msg, '"'))

  # 4️⃣ Push naar GitHub
  # Let op: als je HTTPS gebruikt met PAT, sla je credential helper op
  system("git push origin main")

  message("✅ Package updated locally and pushed to GitHub")
}
