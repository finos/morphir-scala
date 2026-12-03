@echo off
REM kb - knowledge base management for the Morphir knowledge base under kb\.
REM
REM Thin wrapper over the module tools.kb of the main build. Mill compiles it on the first run; later runs are
REM incremental. Progress output goes to stderr, so --json on stdout stays clean and pipeable. It runs from the root of
REM the repository, so a relative path in an option starts there.
setlocal
pushd "%~dp0..\..\.."
call mill.bat --ticker false tools.kb.jvm.run %*
set "KB_EXIT=%ERRORLEVEL%"
popd
exit /b %KB_EXIT%
