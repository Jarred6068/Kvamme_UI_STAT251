# UI_STAT251-03_Spring_2024
The course website for STAT251-03 at the University of Idaho

## Viewing the site locally

The site is static HTML in `docs/`, which is both the R Markdown source folder and the published output. To check
pages before pushing, serve `docs/` with a local web server. Opening the `.html` files directly from disk mostly works,
but some links and scripts behave differently under `file://`.

**1. Rebuild (if you changed any `.Rmd`).** From an R session in the repo root:

```r
source("docs/build_site.R")                 # the whole site
rmarkdown::render("docs/lecturemenu15.Rmd") # or just one page
```

Outside RStudio, point R at a Pandoc first, for example the one bundled with RStudio:

```r
Sys.setenv(RSTUDIO_PANDOC = "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools")
```

**2. Serve `docs/`.** Either of these works. Leave it running and open <http://127.0.0.1:4321/>.

From R (uses `httpuv`, which RStudio/Shiny already install):

```r
httpuv::runStaticServer("docs", host = "127.0.0.1", port = 4321, browse = TRUE)
```

From a terminal opened in the repo root. **Use the block for your shell: the quoting differs.** Command Prompt
needs double quotes around the R code and single quotes inside it; the Git Bash form (single quotes outside) fails
in Command Prompt with `Error: unexpected end of input`. If `Rscript` is not on your PATH, use its full path,
`"C:\Program Files\R\R-4.4.1\bin\x64\Rscript.exe"` (adjust the R version to yours). If port 4321 is already in use
(`address already in use`), a server is already running: open the URL, or pick another port such as 4322.

Command Prompt (`cmd.exe`):

```bat
cd /d "%USERPROFILE%\OneDrive\Documents\GitHub\UI_STAT251-03_Spring_2024"

rem optional: rebuild the whole site first
set RSTUDIO_PANDOC=C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools
Rscript -e "source('docs/build_site.R')"

rem serve docs/ at http://127.0.0.1:4321/ (Ctrl+C to stop)
Rscript -e "httpuv::runStaticServer('docs', host = '127.0.0.1', port = 4321, browse = TRUE)"
```

PowerShell:

```powershell
Set-Location "$env:USERPROFILE\OneDrive\Documents\GitHub\UI_STAT251-03_Spring_2024"

# optional: rebuild the whole site first
$env:RSTUDIO_PANDOC = 'C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools'
& "C:\Program Files\R\R-4.4.1\bin\x64\Rscript.exe" -e "source('docs/build_site.R')"

# serve docs/ at http://127.0.0.1:4321/ (Ctrl+C to stop)
& "C:\Program Files\R\R-4.4.1\bin\x64\Rscript.exe" -e "httpuv::runStaticServer('docs', host = '127.0.0.1', port = 4321, browse = TRUE)"
```

Git Bash (not Command Prompt or PowerShell):

```sh
Rscript -e 'httpuv::runStaticServer("docs", host = "127.0.0.1", port = 4321, browse = FALSE)'
```

The server keeps running until you press Ctrl+C. Or, if Python is
installed: `python -m http.server 4321 --directory docs`.

**3. See changes.** The server reads files straight from `docs/`, so after a re-render just refresh the browser
(Ctrl+F5 if an old copy is cached). Stop the server with Ctrl+C, or `httpuv::stopAllServers()` from R.
