@echo off
rem Serves the course website (docs/) at http://127.0.0.1:4321/ and opens it in the browser.
rem Double-click this file, or run serve_site from Command Prompt in this folder. Ctrl+C stops the server.
cd /d "%~dp0"
Rscript -e "httpuv::runStaticServer('docs', host = '127.0.0.1', port = 4321, browse = TRUE)"
