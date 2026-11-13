# checking file sizes pre-deploy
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
      "\\.DS_Store$"
    ),
    collapse = "|"
  ),
  all_files
)

deploy_files <- all_files[!exclude]

length(deploy_files)

writeLines(
  sort(deploy_files),
  "deploy_file_list.txt"
)

file.edit("deploy_file_list.txt")


# deploy app

deploy_prod <- function() {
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
  
  rsconnect::deployApp(
    appDir = ".",
    appName = "spot_screen",
    account = "jash",
    server = "connect.posit.cloud",
    appFiles = all_files[!exclude],
    forceUpdate = TRUE
  )
}

options(rsconnect.http.timeout = 300)

