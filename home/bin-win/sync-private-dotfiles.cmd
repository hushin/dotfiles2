@echo off
rem sync-private-dotfiles -- cmd.exe / PowerShell entry point.
rem The CLI is implemented once, in Python (~/bin/sync-private-dotfiles); this only forwards to it.
rem Keep this file ASCII-only with CRLF: cmd.exe reads batch files in the OEM codepage.
setlocal
set "SYNC_SCRIPT=%USERPROFILE%\bin\sync-private-dotfiles"
if not exist "%SYNC_SCRIPT%" (
  echo sync-private-dotfiles: %SYNC_SCRIPT% not found, run chezmoi apply 1>&2
  exit /b 1
)

set "SYNC_PY="
set "SYNC_PY_ARGS="
for /f "delims=" %%P in ('where.exe "$PATH:python" 2^>nul') do call :pick_py "%%~P"
if not defined SYNC_PY (
  for /f "delims=" %%P in ('where.exe "$PATH:python3" 2^>nul') do call :pick_py "%%~P"
)
if not defined SYNC_PY (
  for /f "delims=" %%P in ('where.exe "$PATH:py.exe" 2^>nul') do (
    if not defined SYNC_PY (
      set "SYNC_PY=%%~P"
      set "SYNC_PY_ARGS=-3"
    )
  )
)
if not defined SYNC_PY (
  echo sync-private-dotfiles: Python 3 not found in PATH 1>&2
  exit /b 1
)

set "PYTHONUTF8=1"
for %%F in ("%SYNC_PY%") do set "SYNC_PY_EXT=%%~xF"
if /i "%SYNC_PY_EXT%"==".cmd" (
  call "%SYNC_PY%" %SYNC_PY_ARGS% "%SYNC_SCRIPT%" %*
) else if /i "%SYNC_PY_EXT%"==".bat" (
  call "%SYNC_PY%" %SYNC_PY_ARGS% "%SYNC_SCRIPT%" %*
) else (
  "%SYNC_PY%" %SYNC_PY_ARGS% "%SYNC_SCRIPT%" %*
)
exit /b %ERRORLEVEL%

:pick_py
if defined SYNC_PY exit /b 0
set "CAND=%~1"
set "EXT=%~x1"
if /i not "%EXT%"==".exe" if /i not "%EXT%"==".cmd" if /i not "%EXT%"==".bat" exit /b 0
if /i not "%CAND:\WindowsApps\=%"=="%CAND%" exit /b 0
set "SYNC_PY=%CAND%"
exit /b 0
