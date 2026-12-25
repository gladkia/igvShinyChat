## igvShinyChat 0.99.0
* Prepare the first Bioconductor submission (version 0.99.0, URL and BugReports, evaluated vignette code)
* Add a chat panel (`igvChatUI()` / `igvChatServer()`) that turns plain-language requests into validated igvShiny calls
* Harden validation: a region must be a gene symbol, chromosome, `chr:position` or `chr:start-end`; track URLs given by the user must be http(s) or ftp; the number of actions per model reply is limited
* Put index file extensions (`.bai`, `.crai`, `.tbi`) before any URL query string, so a token that covers both files keeps working
