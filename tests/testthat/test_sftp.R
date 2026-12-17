context("test for SFTP data source (tam#39178)")

test_that("sftp_split_host_keys accepts newline, comma and semicolon separators", {
  keys <- "ssh-ed25519 AAAA1\nssh-rsa AAAA2, ecdsa-sha2-nistp256 AAAA3; \n"
  expect_equal(exploratory:::sftp_split_host_keys(keys),
               c("ssh-ed25519 AAAA1", "ssh-rsa AAAA2", "ecdsa-sha2-nistp256 AAAA3"))
  expect_equal(exploratory:::sftp_split_host_keys(""), character(0))
  expect_equal(exploratory:::sftp_split_host_keys(NULL), character(0))
  expect_equal(exploratory:::sftp_split_host_keys(NA), character(0))
})

test_that("sftp_known_hosts_lines uses [host]:port only for a non-default port", {
  keys <- "ssh-ed25519 AAAA1,ssh-rsa AAAA2"
  expect_equal(exploratory:::sftp_known_hosts_lines("example.com", 22, keys),
               c("example.com ssh-ed25519 AAAA1", "example.com ssh-rsa AAAA2"))
  expect_equal(exploratory:::sftp_known_hosts_lines("10.0.0.1", 2222, keys),
               c("[10.0.0.1]:2222 ssh-ed25519 AAAA1", "[10.0.0.1]:2222 ssh-rsa AAAA2"))
  expect_equal(exploratory:::sftp_known_hosts_lines("example.com", 22, ""), character(0))
})

test_that("sftp_parse_keyscan_output drops comments and computes the ssh-keygen fingerprint", {
  # github.com ed25519 host key and the fingerprint printed by ssh-keygen -lf.
  lines <- c("# github.com:22 SSH-2.0-b2ec264",
             "github.com ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl",
             "")
  keys <- exploratory:::sftp_parse_keyscan_output(lines)
  expect_equal(nrow(keys), 1)
  expect_equal(keys$keyType, "ssh-ed25519")
  expect_equal(keys$fingerprint, "SHA256:+DiY3wvvV6TuJJhbpZisF/zLDA0zPMSvHdkr4UvCOqU")
})

test_that("sftp_url encodes each path segment and resolves relative paths from home", {
  expect_equal(exploratory:::sftp_url("example.com", 22, "data/a b.csv"), "sftp://example.com:22/~/data/a%20b.csv")
  expect_equal(exploratory:::sftp_url("example.com", 2222, "/var/data/"), "sftp://example.com:2222/var/data/")
  expect_equal(exploratory:::sftp_url("example.com", 22, ""), "sftp://example.com:22/~/")
  expect_equal(exploratory:::sftp_url("::1", 22, "/x.csv"), "sftp://[::1]:22/x.csv")
  name <- "航空 会社 !\"#$%&'()*+, -.;=@[]^_{|}~ 表.csv"
  url <- exploratory:::sftp_url("example.com", 22, paste0("/data/", name))
  expect_equal(url, paste0("sftp://example.com:22/data/", curl::curl_escape(name)))
})

test_that("sftp_join_path joins folder and name", {
  expect_equal(exploratory:::sftp_join_path("", "a.csv"), "a.csv")
  expect_equal(exploratory:::sftp_join_path("/data/", "a.csv"), "/data/a.csv")
  expect_equal(exploratory:::sftp_join_path("data", "a.csv"), "data/a.csv")
})

test_that("sftp_parse_listing parses a long listing", {
  lines <- c("drwxr-xr-x    6 hide wheel         192 Sep 28 23:28 .",
             "drwxr-xr-x   17 hide wheel         544 Sep 28 23:28 ..",
             "-rw-r--r--    1 hide wheel          12 Sep 28 23:28 sales 2025.csv",
             "lrwxr-xr-x    1 hide wheel          10 Jan  3  2024 latest.csv -> sales 2025.csv",
             "drwxr-xr-x    2 hide wheel          64 Sep 28 23:28 sub",
             "")
  items <- exploratory:::sftp_parse_listing(lines)
  expect_equal(items$name, c("sales 2025.csv", "latest.csv", "sub"))
  expect_equal(items$isdir, c(FALSE, FALSE, TRUE))
  expect_equal(items$size, c(12, 10, 64))
  expect_equal(items$lastModified[2], "Jan  3  2024")
})

test_that("sftp_stop_with_error maps curl errors to EXP-DATASRC codes", {
  expect_error(exploratory:::sftp_stop_with_error(simpleError("Login denied [h]:\nAuthentication failure"), "h"), "EXP-DATASRC-38")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("SSL peer certificate or SSH remote key was not OK [h]"), "h"), "EXP-DATASRC-39")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("Remote file not found [h]:"), "h", "/a.csv"), "EXP-DATASRC-40")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("Failed to connect to h port 22"), "h"), "EXP-DATASRC-41")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("something else"), "h"), "something else")
})

test_that("sftp_stop_with_error maps libssh backend messages too", {
  expect_error(exploratory:::sftp_stop_with_error(simpleError("SSH public key authentication failed: Access denied"), "h"), "EXP-DATASRC-38")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("Host key verification failed: not in known_hosts"), "h"), "EXP-DATASRC-39")
  expect_error(exploratory:::sftp_stop_with_error(simpleError("Operation too slow. Less than 1 bytes/sec transferred the last 60 seconds"), "h"), "EXP-DATASRC-41")
})

test_that("the download cache key depends on credentials and host keys but not on the key file path", {
  k1 <- tempfile(); k2 <- tempfile(); k3 <- tempfile()
  writeLines("key-A", k1); writeLines("key-A", k2); writeLines("key-B", k3)
  h <- function(...) exploratory:::sftp_cache_hash("example.com", 22, "u", "/a.csv", ...)
  expect_equal(h(keyFile = k1, hostKeys = "ssh-ed25519 AAAA"), h(keyFile = k2, hostKeys = "ssh-ed25519 AAAA"))
  expect_false(h(keyFile = k1, hostKeys = "ssh-ed25519 AAAA") == h(keyFile = k3, hostKeys = "ssh-ed25519 AAAA"))
  expect_false(h(keyFile = k1, hostKeys = "ssh-ed25519 AAAA") == h(keyFile = k1, hostKeys = "ssh-ed25519 BBBB"))
  expect_false(h(password = "p1") == h(password = "p2"))
  expect_false(h(keyFile = k1, passphrase = "x") == h(keyFile = k1, passphrase = "y"))
  expect_equal(h(), h(password = NULL, keyFile = NA, passphrase = "", hostKeys = NULL))
  unlink(c(k1, k2, k3))
})

# Platform independent: Windows has no POSIX mode bits, so the decision (which files get chmod 0600) is checked by recording the Sys.chmod calls.
test_that("only a temporary private key file is restricted to the owner, other files are untouched", {
  chmodCalls <- list()
  testthat::local_mocked_bindings(
    Sys.chmod = function(paths, mode = "0777", use_umask = TRUE) { chmodCalls[[length(chmodCalls) + 1]] <<- list(paths = paths, mode = mode); invisible(TRUE) },
    .package = "base"
  )
  tmpKey <- tempfile(); writeLines("k", tmpKey)
  outside <- file.path(path.expand("~"), paste0(".sftp_test_key_", Sys.getpid()))
  writeLines("k", outside)
  on.exit(unlink(c(tmpKey, outside)), add = TRUE)
  exploratory:::sftp_restrict_temp_key_permission(tmpKey)
  expect_length(chmodCalls, 1)
  expect_equal(normalizePath(chmodCalls[[1]]$paths, winslash = "/"), normalizePath(tmpKey, winslash = "/"))
  expect_equal(chmodCalls[[1]]$mode, "0600")
  exploratory:::sftp_restrict_temp_key_permission(outside)
  expect_length(chmodCalls, 1) # a file outside tempdir() is never touched.
  expect_silent(exploratory:::sftp_restrict_temp_key_permission(file.path(tempdir(), "no_such_key_file")))
})

# The real file mode only exists on POSIX. Gate the registration (not skip_on_os) so the Windows run reports no skipped test.
if (.Platform$OS.type != "windows") {
  test_that("a temporary private key file really ends up with mode 600, other files keep theirs", {
    tmpKey <- tempfile(); writeLines("k", tmpKey); Sys.chmod(tmpKey, "644", use_umask = FALSE)
    exploratory:::sftp_restrict_temp_key_permission(tmpKey)
    expect_equal(format(file.info(tmpKey)$mode), "600")
    outside <- file.path(path.expand("~"), paste0(".sftp_test_key_", Sys.getpid()))
    writeLines("k", outside); Sys.chmod(outside, "644", use_umask = FALSE)
    exploratory:::sftp_restrict_temp_key_permission(outside)
    expect_equal(format(file.info(outside)$mode), "644")
    unlink(c(tmpKey, outside))
  })
}

test_that("the SFTP read buffer is large enough to pipeline reads and is set on every handle (performance)", {
  # libcurl's default 16 KB buffer made SFTP downloads ~14x slower than OpenSSH on a 50 ms link (1.1 MB/s vs 15 MB/s).
  # 512 KB already reaches the link speed; libcurl caps the option at 10 MB.
  expect_gte(exploratory:::SFTP_BUFFER_SIZE_BYTES, 512L * 1024L)
  expect_lte(exploratory:::SFTP_BUFFER_SIZE_BYTES, 10L * 1024L * 1024L)
  body <- paste(deparse(exploratory:::sftp_create_handle), collapse = " ")
  expect_match(body, "buffersize = SFTP_BUFFER_SIZE_BYTES", fixed = TRUE)
})

test_that("sftp_create_handle refuses a connection without host keys", {
  skip_if_not("sftp" %in% curl::curl_version()$protocols)
  expect_error(exploratory:::sftp_create_handle("example.com", 22, "u", "p", "", "", ""), "EXP-DATASRC-37")
})

# Live tests against a real SFTP server. Set these environment variables to run them:
#   EXP_TEST_SFTP_HOST, EXP_TEST_SFTP_PORT, EXP_TEST_SFTP_USER, EXP_TEST_SFTP_KEYFILE,
#   EXP_TEST_SFTP_DIR (a folder that has sales_2025.csv and sales_2026.csv with columns a,b, and the rds folder described below).
live_sftp <- function() {
  skip_if_not(nzchar(Sys.getenv("EXP_TEST_SFTP_HOST")), "EXP_TEST_SFTP_HOST is not set")
  skip_if_not("sftp" %in% curl::curl_version()$protocols, "curl does not support sftp")
  host <- Sys.getenv("EXP_TEST_SFTP_HOST")
  port <- as.integer(Sys.getenv("EXP_TEST_SFTP_PORT", "22"))
  keys <- getSFTPHostKeys(host, port)
  list(host = host, port = port, user = Sys.getenv("EXP_TEST_SFTP_USER"),
       keyFile = Sys.getenv("EXP_TEST_SFTP_KEYFILE"), dir = Sys.getenv("EXP_TEST_SFTP_DIR"),
       hostKeys = paste(paste(keys$keyType, keys$key), collapse = ","))
}

# Runs func(s) in a new R process that has loaded only this package, and returns its value.
# With the native libraries that earlier test files load into the testthat process, libcurl's SFTP client on Linux
# segfaults and takes the whole test run with it (tam#41861). Which files run earlier changes with the Jenkins shards.
# func must not use anything from this file: callr sends it without its environment.
in_fresh_r <- function(func, s) {
  callr::r(function(root, func, s) {
    pkgload::load_all(root, quiet = TRUE)
    func(s)
  }, args = list(root = normalizePath(testthat::test_path("..", "..")), func = func, s = s), timeout = 300)
}

test_that("live: list, download, merge and search files", {
  s <- live_sftp()
  res <- in_fresh_r(function(s) {
    conn <- list(host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = s$hostKeys)
    call <- function(f, ...) do.call(f, c(conn, list(...)))
    list(
      items = call(exploratory::listItemsInSFTP, folder = s$dir),
      df = call(exploratory::getCSVFileFromSFTP, fileName = exploratory:::sftp_join_path(s$dir, "sales_2025.csv"), delim = ","),
      merged = call(exploratory::searchAndGetCSVFilesFromSFTP, searchKeyword = "^sales_", folder = s$dir, delim = ",")
    )
  }, s)
  expect_true(all(c("sales_2025.csv", "sales_2026.csv") %in% res$items$name))
  expect_equal(colnames(res$df), c("a", "b"))
  expect_equal(colnames(res$merged), c("id", "a", "b"))
  expect_setequal(unique(res$merged$id), c("sales_2025.csv", "sales_2026.csv"))
})

test_that("live: a wrong host key and a missing file are reported", {
  s <- live_sftp()
  messages <- in_fresh_r(function(s) {
    messageOf <- function(expr) tryCatch({ expr; "no error" }, error = conditionMessage)
    wrongKey <- "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl"
    list(
      wrongKey = messageOf(exploratory::listItemsInSFTP(host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = wrongKey, folder = s$dir)),
      missingFile = messageOf(exploratory::downloadDataFileFromSFTP(host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = s$hostKeys,
                                                                    filePath = exploratory:::sftp_join_path(s$dir, "no_such_file.csv")))
    )
  }, s)
  expect_match(messages$wrongKey, "EXP-DATASRC-39", fixed = TRUE)
  expect_match(messages$missingFile, "EXP-DATASRC-40", fixed = TRUE)
})

# The rds folder of EXP_TEST_SFTP_DIR has:
#   sales_2025.rds, sales_2026.rds - data frames with region (factor, levels west/east and north/west), date (Date),
#                                    updated (POSIXct, Asia/Tokyo, 10:30) and a numeric column with a Japanese name.
#   not_a_data_frame.rds           - a list.
test_that("live: an RDS file is imported with its column types", {
  s <- live_sftp()
  df <- in_fresh_r(function(s) {
    exploratory::getRDSFileFromSFTP(exploratory:::sftp_join_path(s$dir, "rds/sales_2025.rds"),
                                    host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = s$hostKeys)
  }, s)
  dates <- c("2025-01-15", "2025-02-15")
  expected <- data.frame(
    region = factor(c("east", "west"), levels = c("west", "east")),
    date = as.Date(dates),
    updated = as.POSIXct(paste(dates, "10:30:00"), tz = "Asia/Tokyo"),
    `売上` = c(100, 200),
    check.names = FALSE
  )
  expect_identical(df, expected)
})

test_that("live: RDS files are merged, from a file list and from a search", {
  s <- live_sftp()
  res <- in_fresh_r(function(s) {
    conn <- list(host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = s$hostKeys)
    folder <- exploratory:::sftp_join_path(s$dir, "rds")
    files <- exploratory:::sftp_join_path(folder, "sales_2025.rds")
    files <- c(files, exploratory:::sftp_join_path(folder, "sales_2026.rds"))
    list(
      merged = do.call(exploratory::getRDSFilesFromSFTP, c(conn, list(files = files))),
      searched = do.call(exploratory::searchAndGetRDSFilesFromSFTP, c(conn, list(searchKeyword = "^sales_", folder = folder)))
    )
  }, s)
  for (df in res) {
    df <- df[order(df$date), ]
    expect_equal(df$id, rep(c("sales_2025.rds", "sales_2026.rds"), each = 2))
    expect_equal(as.character(df$region), c("east", "west", "west", "north"))
    expect_setequal(levels(df$region), c("west", "east", "north"))
    expect_s3_class(df$date, "Date")
    expect_s3_class(df$updated, "POSIXct")
    expect_equal(df[["売上"]], c(100, 200, 300, 400))
  }
})

test_that("live: an RDS file that does not contain a data frame is rejected", {
  s <- live_sftp()
  message <- in_fresh_r(function(s) {
    tryCatch({
      exploratory::getRDSFileFromSFTP(exploratory:::sftp_join_path(s$dir, "rds/not_a_data_frame.rds"),
                                      host = s$host, port = s$port, user = s$user, keyFile = s$keyFile, hostKeys = s$hostKeys)
      "no error"
    }, error = conditionMessage)
  }, s)
  expect_match(message, "EXP-DATASRC-43", fixed = TRUE)
})

test_that("getSFTPHostKeys rejects a host that looks like an option", {
  expect_error(exploratory:::getSFTPHostKeys("-f/etc/passwd"), "EXP-DATASRC-41")
})

# ssh-keyscan of OpenSSH_for_Windows 9.5 aborts with "unsupported KEX method sntrup761x25519-sha512@openssh.com"
# and prints no key. getSFTPHostKeys reads the keys with ssh.
ed25519Key <- "AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl"
sshGot <- function(keyType, key = ed25519Key, host = "example.com") {
  list(output = "Permission denied (publickey).", knownHosts = paste(host, keyType, key))
}
sshNoSuchType <- list(output = "Unable to negotiate with 10.0.0.1 port 22: no matching host key type found.")
sshTimedOut <- list(output = "ssh: connect to host example.com port 22: Connection timed out")
sshBroken <- list(output = "command-line: line 0: Bad configuration option: x")

# Replace the OpenSSH commands. The i-th ssh run gets sshAnswers[[i]]. Returns an environment recording the runs.
# A server that answers ssh-keyscan shows its banner even when the key exchange then fails.
keyscanBanner <- "# example.com:22 SSH-2.0-OpenSSH_9.6p1"
fake_openssh <- function(keyscanLines = keyscanBanner, keyscanErrors = character(0), sshAnswers = list(), available = c("ssh-keyscan", "ssh"),
                         windows = FALSE, env = parent.frame()) {
  calls <- new.env()
  calls$ssh <- list()
  calls$commands <- character(0)
  testthat::local_mocked_bindings(
    sftp_is_windows = function() windows,
    sftp_find_openssh_command = function(name) if (name %in% available) name else "",
    sftp_run_command = function(command, args, ...) {
      calls$commands <- c(calls$commands, command)
      if (command == "ssh-keyscan") {
        return(list(stdout = keyscanLines, stderr = keyscanErrors))
      }
      calls$ssh[[length(calls$ssh) + 1]] <- list(args = args, dir = getwd())
      answer <- sshAnswers[[length(calls$ssh)]]
      if (!is.null(answer$knownHosts)) {
        writeLines(answer$knownHosts, sub("^UserKnownHostsFile=", "", grep("^UserKnownHostsFile=", args, value = TRUE)))
      }
      list(stdout = character(0), stderr = answer$output)
    },
    .package = "exploratory", .env = env)
  calls
}

sshArg <- function(call, flag) call$args[which(call$args == flag) + 1]

test_that("getSFTPHostKeys reads every key type with ssh when ssh-keyscan returns no key", {
  calls <- fake_openssh(sshAnswers = list(sshGot("ssh-ed25519"), sshGot("ecdsa-sha2-nistp256"), sshGot("ssh-rsa")))
  keys <- exploratory::getSFTPHostKeys("example.com", 22)
  expect_equal(keys$keyType, c("ssh-ed25519", "ecdsa-sha2-nistp256", "ssh-rsa"))
  expect_equal(keys$fingerprint[[1]], "SHA256:+DiY3wvvV6TuJJhbpZisF/zLDA0zPMSvHdkr4UvCOqU")
  algorithms <- vapply(calls$ssh, function(call) grep("^HostKeyAlgorithms=", call$args, value = TRUE), character(1))
  expect_equal(algorithms, c("HostKeyAlgorithms=ssh-ed25519",
                             "HostKeyAlgorithms=ecdsa-sha2-nistp256,ecdsa-sha2-nistp384,ecdsa-sha2-nistp521",
                             "HostKeyAlgorithms=rsa-sha2-512,rsa-sha2-256,ssh-rsa"))
})

test_that("getSFTPHostKeys does not run ssh when ssh-keyscan returns keys", {
  calls <- fake_openssh(keyscanLines = paste("example.com ssh-ed25519", ed25519Key))
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, "ssh-ed25519")
  expect_length(calls$ssh, 0)
})

test_that("reading with ssh never touches the user's ssh files and removes its own", {
  workingDir <- getwd()
  calls <- fake_openssh(sshAnswers = list(sshGot("ssh-ed25519", host = "[example.com]:2222"), sshNoSuchType, sshNoSuchType))
  expect_equal(exploratory::getSFTPHostKeys("example.com", 2222)$keyType, "ssh-ed25519")
  call <- calls$ssh[[1]]
  expect_equal(sshArg(call, "-F"), "none")
  expect_equal(sshArg(call, "-p"), "2222")
  expect_true(all(c("-n", "BatchMode=yes", "PreferredAuthentications=none", "IdentityFile=none", "IdentityAgent=none",
                    "StrictHostKeyChecking=accept-new", "ConnectTimeout=10") %in% call$args))
  # A bare file name: ssh splits UserKnownHostsFile at spaces, so a temp folder with a space must not be in it.
  knownHosts <- sub("^UserKnownHostsFile=", "", grep("^UserKnownHostsFile=", call$args, value = TRUE))
  expect_equal(knownHosts, basename(knownHosts))
  expect_true(paste0("GlobalKnownHostsFile=", knownHosts) %in% call$args)
  expect_equal(normalizePath(call$dir), normalizePath(tempdir()))
  expect_false(file.exists(file.path(tempdir(), knownHosts)))
  expect_equal(getwd(), workingDir)
})

test_that("reading with ssh logs in as the given user, never as the local login name", {
  runWithUser <- function(user) {
    calls <- fake_openssh(sshAnswers = list(sshGot("ssh-ed25519"), sshNoSuchType, sshNoSuchType))
    exploratory::getSFTPHostKeys("example.com", user = user)
    sshArg(calls$ssh[[1]], "-l")
  }
  expect_equal(runWithUser("sftp.user@corp"), shQuote("sftp.user@corp"))
  expect_equal(runWithUser("DOMAIN\\user"), shQuote("DOMAIN\\user"))
  expect_equal(runWithUser("svc$"), shQuote("svc$"))
  expect_equal(runWithUser("trailing\\"), shQuote("exploratory"))
  expect_equal(runWithUser(""), shQuote("exploratory"))
  expect_equal(runWithUser(NULL), shQuote("exploratory"))
  expect_equal(runWithUser("-oProxyCommand=x"), shQuote("exploratory"))
  expect_equal(runWithUser("a b"), shQuote("exploratory"))
})

test_that("reading with ssh stops after one run when the server does not answer", {
  calls <- fake_openssh(sshAnswers = list(sshTimedOut))
  expect_error(exploratory::getSFTPHostKeys("example.com"), "EXP-DATASRC-41")
  expect_length(calls$ssh, 1)
})

test_that("reading with ssh skips a key type the server does not have", {
  calls <- fake_openssh(sshAnswers = list(sshNoSuchType, sshGot("ecdsa-sha2-nistp256"), sshGot("ssh-rsa")))
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, c("ecdsa-sha2-nistp256", "ssh-rsa"))
})

test_that("reading with ssh keeps going after a failed run once the server has answered", {
  calls <- fake_openssh(sshAnswers = list(sshGot("ssh-ed25519"), sshTimedOut, sshGot("ssh-rsa")))
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, c("ssh-ed25519", "ssh-rsa"))
})

test_that("getSFTPHostKeys works without ssh-keyscan, and reports when neither command exists", {
  fake_openssh(sshAnswers = list(sshGot("ssh-ed25519"), sshNoSuchType, sshNoSuchType), available = "ssh")
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, "ssh-ed25519")
  fake_openssh(available = character(0))
  expect_error(exploratory::getSFTPHostKeys("example.com"), "EXP-DATASRC-42 :: [] :: ", fixed = TRUE)
})

test_that("on Windows ssh is asked first, so a click does not wait for the failing ssh-keyscan", {
  calls <- fake_openssh(sshAnswers = list(sshGot("ssh-ed25519"), sshGot("ecdsa-sha2-nistp256"), sshGot("ssh-rsa")),
                        windows = TRUE)
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, c("ssh-ed25519", "ecdsa-sha2-nistp256", "ssh-rsa"))
  expect_equal(calls$commands, c("ssh", "ssh", "ssh"))
})

test_that("on Windows ssh-keyscan is still tried when ssh fails for a reason other than the connection", {
  calls <- fake_openssh(keyscanLines = paste("example.com ssh-ed25519", ed25519Key), sshAnswers = list(sshBroken),
                        windows = TRUE)
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, "ssh-ed25519")
  expect_equal(calls$commands, c("ssh", "ssh-keyscan"))
})

test_that("on Windows an unreachable server does not also wait for ssh-keyscan", {
  calls <- fake_openssh(sshAnswers = list(sshTimedOut), windows = TRUE)
  expect_error(exploratory::getSFTPHostKeys("example.com"), "EXP-DATASRC-41")
  expect_equal(calls$commands, "ssh")
})

test_that("sftp_run_command returns the standard output and the error output apart", {
  rscript <- file.path(R.home("bin"), "Rscript")
  args <- c("-e", shQuote("cat('out'); message('err')"))
  expect_equal(exploratory:::sftp_run_command(rscript, args), list(stdout = "out", stderr = "err"))
})

test_that("an unreachable server does not also wait for ssh after ssh-keyscan", {
  calls <- fake_openssh(keyscanLines = character(0),
                        keyscanErrors = "getaddrinfo no-such-host: nodename nor servname provided, or not known")
  expect_error(exploratory::getSFTPHostKeys("no-such-host"), "EXP-DATASRC-41")
  expect_equal(calls$commands, "ssh-keyscan")
})

test_that("an older ssh-keyscan that writes its banner to the error output still counts as an answer", {
  calls <- fake_openssh(keyscanLines = character(0), keyscanErrors = keyscanBanner,
                        sshAnswers = list(sshGot("ssh-ed25519"), sshNoSuchType, sshNoSuchType))
  expect_equal(exploratory::getSFTPHostKeys("example.com")$keyType, "ssh-ed25519")
})

# The only test that runs the real OpenSSH commands: the mocks above cannot see a key exchange failure or a command
# that does not exit. It needs a reachable server, but no SFTP support in curl and no credential.
test_that("live: host keys are read with the OpenSSH commands of this machine within seconds", {
  skip_if_not(nzchar(Sys.getenv("EXP_TEST_SFTP_HOST")), "EXP_TEST_SFTP_HOST is not set")
  elapsed <- system.time(
    keys <- exploratory::getSFTPHostKeys(Sys.getenv("EXP_TEST_SFTP_HOST"),
                                         as.integer(Sys.getenv("EXP_TEST_SFTP_PORT", "22")),
                                         user = Sys.getenv("EXP_TEST_SFTP_USER"))
  )[["elapsed"]]
  expect_gt(nrow(keys), 0)
  expect_lt(elapsed, 8)
})

# tam#41861: RDS files on SFTP. The download is mocked to return the local fixture path, so no server is needed.
rds_fixture <- function(obj) {
  path <- tempfile(fileext = ".rds")
  saveRDS(obj, path)
  path
}

rds_typed_df <- function() {
  data.frame(
    f = factor(c("b", "a"), levels = c("b", "a")),
    o = factor(c("low", "high"), levels = c("low", "high"), ordered = TRUE),
    d = as.Date(c("2026-01-01", "2026-12-31")),
    t = as.POSIXct(c("2026-01-01 10:00:00", "2026-12-31 23:59:59"), tz = "Asia/Tokyo"),
    i = 1:2,
    l = c(TRUE, NA),
    `航空 会社 !"#$%&'()*+, -./:;<=>?@[]^_{|}~ 表` = c("001", "002"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

test_that("getRDSFileFromSFTP returns the data frame with its column types", {
  df <- rds_typed_df()
  path <- rds_fixture(df)
  testthat::local_mocked_bindings(downloadDataFileFromSFTP = function(..., filePath) path)
  expect_identical(getRDSFileFromSFTP("/data/航空 会社.rds", host = "h"), df)
})

test_that("getRDSFileFromSFTP rejects an RDS that is not a data frame", {
  path <- rds_fixture(list(a = 1))
  testthat::local_mocked_bindings(downloadDataFileFromSFTP = function(..., filePath) path)
  expect_error(getRDSFileFromSFTP("/data/model.rds", host = "h"), "EXP-DATASRC-43 :: \"/data/model.rds\"", fixed = TRUE)
})

test_that("getRDSFileFromSFTP reports a file that is not RDS", {
  path <- tempfile(fileext = ".rds")
  writeLines("a,b", path)
  testthat::local_mocked_bindings(downloadDataFileFromSFTP = function(..., filePath) path)
  expect_error(suppressWarnings(getRDSFileFromSFTP("/data/broken.rds", host = "h")), "EXP-DATASRC-13", fixed = TRUE)
})

test_that("getRDSFilesFromSFTP merges files with an id column and unions factor levels", {
  paths <- c(`/a.rds` = rds_fixture(data.frame(f = factor("x"), n = 1L)), `/b.rds` = rds_fixture(data.frame(f = factor("y"), n = 2L)))
  testthat::local_mocked_bindings(downloadDataFileFromSFTP = function(..., filePath) paths[[filePath]])
  df <- getRDSFilesFromSFTP(c("/a.rds", "/b.rds"), host = "h")
  expect_equal(df$id, c("a.rds", "b.rds"))
  expect_equal(df$n, c(1L, 2L))
  expect_equal(as.character(df$f), c("x", "y"))
  preview <- getRDSFilesFromSFTP(c("/a.rds", "/b.rds"), host = "h", forPreview = TRUE)
  expect_equal(preview$id, "a.rds")
})

test_that("getRDSFilesFromSFTP fails when one of the files is not a data frame", {
  paths <- c(`/a.rds` = rds_fixture(data.frame(n = 1L)), `/b.rds` = rds_fixture(1:3))
  testthat::local_mocked_bindings(downloadDataFileFromSFTP = function(..., filePath) paths[[filePath]])
  expect_error(getRDSFilesFromSFTP(c("/a.rds", "/b.rds"), host = "h"), "EXP-DATASRC-43", fixed = TRUE)
})

test_that("searchAndGetRDSFilesFromSFTP reads only the matched files", {
  paths <- c(`dir/a.rds` = rds_fixture(data.frame(n = 1L)))
  testthat::local_mocked_bindings(
    listItemsInSFTP = function(...) data.frame(name = c("a.rds", "a.csv"), isdir = FALSE, stringsAsFactors = FALSE),
    downloadDataFileFromSFTP = function(..., filePath) paths[[filePath]]
  )
  df <- searchAndGetRDSFilesFromSFTP("\\.rds$", host = "h", folder = "dir")
  expect_equal(df$id, "a.rds")
})
