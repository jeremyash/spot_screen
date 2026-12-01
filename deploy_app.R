
# Spot Screen & Superfog Screener
# Purpose: Review deployment files and deploy to Posit Connect Cloud.
# Source: RxSmoke spot_screen project.


# 1. Identify Deployment Files ----

get_deploy_files <- function() {

  all_files <- list.files(
    ".",
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )

  exclude <- grepl(
    paste(
      c(
        "^\\.git/",
        "^\\.github/",
        "^archive/",
        "^cache/",
        "^ndfd_region8/",
        "^sfog_pngs/",
        "^r8_forests/",
        "\\.DS_Store$",
        "^spreadsheet-archive-old-repo/",
        "^scripts/archive_product_text\\.R$",
        "^scripts/rebuild_archive_from_cache_history\\.R$",
        "^deploy_file_list\\.txt$",
        "^\\.Rproj.user/",
        "^\\.gitignore$"
      ),
      collapse = "|"
    ),
    all_files
  )

  all_files[!exclude]
}


# 2. Check Files Before Deployment ----

deploy_files <- get_deploy_files()

cat("Files to deploy:", length(deploy_files), "\n")

writeLines(
  sort(deploy_files),
  "deploy_file_list.txt"
)

file.edit("deploy_file_list.txt")


# 3. Deploy Application ----

deploy_prod <- function() {

  rsconnect::deployApp(
    appDir = ".",
    appName = "spot_screen",
    account = "jash",
    server = "connect.posit.cloud",
    appFiles = get_deploy_files(),
    forceUpdate = TRUE
  )
}


# 4. Deployment Settings ----

options(rsconnect.http.timeout = 300)


# 5. Run Deployment ----

# Uncomment the following line when ready to deploy:
# deploy_prod()
