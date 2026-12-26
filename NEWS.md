## igvShinyChat 0.99.0
* Prepare the first Bioconductor submission (version 0.99.0, URL and BugReports, evaluated vignette code)
* Add a chat panel (`igvChatUI()` / `igvChatServer()`) that turns plain-language requests into validated igvShiny calls
* Harden validation: a region must be a gene symbol, chromosome, `chr:position` or `chr:start-end`; track URLs given by the user must be http(s) or ftp; the number of actions per model reply is limited
* Report a track as added only after igv.js has added it, and say when a load failed (needs igvShiny 1.11.5)
* Fix loading of GFF3 tracks, which always failed; a plain `.gff3` file is read whole, without an index
* Fix index URLs of BAM, CRAM and GFF3 files with an access token in the query string: the extension now goes on the file name
* Fix zoom and pan as the first request in a session: the chat asks the browser for its window at the start (an app that starts at coordinates)
