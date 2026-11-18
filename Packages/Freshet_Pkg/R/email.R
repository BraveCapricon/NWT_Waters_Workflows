# Email ---------------------------------------------------------------------

#' Send an HTML email through Outlook
#'
#' Sends an email with the Outlook desktop app on this computer (via
#' PowerShell and Outlook's COM interface), from the account signed in to
#' Outlook. No password or SMTP settings are needed, and it works on networks
#' that block outside mail servers (e.g. Gmail SMTP).
#'
#' Outlook must be installed and the Windows user must be logged in (when run
#' from Task Scheduler, choose "Run only when user is logged on"). The message
#' goes through the Outlook Outbox, so Outlook does not need to be open, but
#' if it is closed the message is sent the next time Outlook starts.
#'
#' @param to Recipient address(es), a character vector.
#' @param subject Subject line.
#' @param html_body HTML for the message body (a full document or a fragment).
#' @param attachments Optional paths of files to attach.
#' @param cc Optional CC address(es).
#' @return `TRUE` invisibly if Outlook accepted the message; errors otherwise.
#' @export
#' @examples
#' \dontrun{
#' send_outlook_email("me@example.com", "Test", "<p>Hello</p>")
#' }
send_outlook_email <- function(to, subject, html_body, attachments = NULL, cc = NULL) {
  if (.Platform$OS.type != "windows") stop("send_outlook_email() only works on Windows.")
  if (length(attachments)) {
    missing_files <- attachments[!file.exists(attachments)]
    if (length(missing_files)) stop("Attachment(s) not found: ", paste(missing_files, collapse = ", "))
    attachments <- normalizePath(attachments)
  }

  # Body and settings go through files, so quoting / length / unicode are not an issue
  tmp  <- tempfile("outlook_mail_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  body_file <- file.path(tmp, "body.html")
  att_file  <- file.path(tmp, "attachments.txt")
  ps1       <- file.path(tmp, "send.ps1")
  writeLines(enc2utf8(html_body), body_file, useBytes = TRUE)
  writeLines(enc2utf8(as.character(attachments)), att_file, useBytes = TRUE)

  script <- c(
    "param([string]$To, [string]$Cc, [string]$Subject, [string]$BodyFile, [string]$AttFile)",
    "$ErrorActionPreference = 'Stop'",
    "try {",
    "  $outlook = New-Object -ComObject Outlook.Application",
    "  $mail = $outlook.CreateItem(0)",
    "  $mail.To = $To",
    "  if ($Cc) { $mail.CC = $Cc }",
    "  $mail.Subject = $Subject",
    "  $mail.HTMLBody = [System.IO.File]::ReadAllText($BodyFile, [System.Text.Encoding]::UTF8)",
    "  foreach ($a in [System.IO.File]::ReadAllLines($AttFile, [System.Text.Encoding]::UTF8)) {",
    "    if ($a.Trim()) { [void]$mail.Attachments.Add($a) }",
    "  }",
    "  $mail.Send()",
    "  Write-Output 'SENT'",
    "  exit 0",
    "} catch {",
    "  Write-Output ('OUTLOOK ERROR: ' + $_.Exception.Message)",
    "  exit 1",
    "}"
  )
  writeLines(script, ps1)

  q <- function(x) shQuote(x, type = "cmd")
  out <- suppressWarnings(system2(
    "powershell",
    c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", q(ps1),
      "-To", q(paste(to, collapse = "; ")),
      if (length(cc)) c("-Cc", q(paste(cc, collapse = "; "))),
      "-Subject", q(subject),
      "-BodyFile", q(body_file),
      "-AttFile", q(att_file)),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0 || !any(grepl("^SENT", out))) {
    stop("Email not sent: ", paste(out, collapse = " "))
  }
  message("Email sent to ", paste(to, collapse = ", "), ": ", subject)
  invisible(TRUE)
}
