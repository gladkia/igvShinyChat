## igvShinyChat 0.99.0
* Prepare the first Bioconductor submission (version 0.99.0, URL and BugReports, evaluated vignette code)
* Add a chat panel (`igvChatUI()` / `igvChatServer()`) that turns plain-language requests into validated igvShiny calls
* Harden validation: a region must be a gene symbol, chromosome or `chr:start-end`; track URLs must be http(s) or ftp; at most 10 actions per model reply
* Put index file extensions (`.bai`, `.crai`, `.tbi`) before any URL query string, so signed URLs get a working index URL
