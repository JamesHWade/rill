# Stand-ins for the programs the Mac service calls, so tests never touch a real
# database, launchd, or Tailscale.
local_service <- function(
  programs,
  frame = parent.frame(),
  home_name = "home"
) {
  directory <- withr::local_tempdir(.local_envir = frame)
  bin <- file.path(directory, "bin")
  dir.create(bin)
  for (name in names(programs)) {
    writeLines(c("#!/bin/sh", programs[[name]]), file.path(bin, name))
  }
  Sys.chmod(list.files(bin, full.names = TRUE), mode = "0755")
  home <- file.path(directory, home_name)

  list(
    home = home,
    run = function(command) {
      output <- suppressWarnings(system2(
        "/bin/bash",
        c(shQuote(rill_package_file("local", "rill")), command),
        env = c(
          paste0("PATH=", shQuote(paste0(bin, ":/usr/bin:/bin"))),
          paste0("RILL_HOME=", shQuote(home)),
          paste0("RILL_AGENTS_DIR=", shQuote(file.path(directory, "agents")))
        ),
        stdout = TRUE,
        stderr = TRUE
      ))
      list(status = attr(output, "status") %||% 0L, output = output)
    }
  )
}

local_service_tailscale <- function(login) {
  sprintf(
    "echo '%s'",
    jsonlite::toJSON(
      list(
        Self = list(DNSName = "mac.tail1234.ts.net.", UserID = 7),
        User = list(`7` = list(LoginName = login))
      ),
      auto_unbox = TRUE
    )
  )
}
