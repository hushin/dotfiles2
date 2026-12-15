@echo off
rem agent-view -- cmd.exe / PowerShell entry point.
rem The CLI is implemented once, in Python (~/bin/agent-view); this only forwards to it.
rem Keep this file ASCII-only with CRLF: cmd.exe reads batch files in the OEM codepage.
setlocal
set "AGENT_VIEW_SCRIPT=%USERPROFILE%\bin\agent-view"
if not exist "%AGENT_VIEW_SCRIPT%" (
  echo agent-view: %AGENT_VIEW_SCRIPT% not found, run chezmoi apply 1>&2
  exit /b 1
)

set "AGENT_VIEW_PY="
set "AGENT_VIEW_PY_ARGS="
for /f "delims=" %%P in ('where.exe "$PATH:python" 2^>nul') do call :pick_py "%%~P"
if not defined AGENT_VIEW_PY (
  for /f "delims=" %%P in ('where.exe "$PATH:python3" 2^>nul') do call :pick_py "%%~P"
)
if not defined AGENT_VIEW_PY (
  for /f "delims=" %%P in ('where.exe "$PATH:py.exe" 2^>nul') do (
    if not defined AGENT_VIEW_PY (
      set "AGENT_VIEW_PY=%%~P"
      set "AGENT_VIEW_PY_ARGS=-3"
    )
  )
)
if not defined AGENT_VIEW_PY (
  echo agent-view: Python 3 not found in PATH 1>&2
  exit /b 1
)

set "PYTHONUTF8=1"
for %%F in ("%AGENT_VIEW_PY%") do set "AGENT_VIEW_PY_EXT=%%~xF"
if /i "%AGENT_VIEW_PY_EXT%"==".cmd" (
  call "%AGENT_VIEW_PY%" %AGENT_VIEW_PY_ARGS% "%AGENT_VIEW_SCRIPT%" %*
) else if /i "%AGENT_VIEW_PY_EXT%"==".bat" (
  call "%AGENT_VIEW_PY%" %AGENT_VIEW_PY_ARGS% "%AGENT_VIEW_SCRIPT%" %*
) else (
  "%AGENT_VIEW_PY%" %AGENT_VIEW_PY_ARGS% "%AGENT_VIEW_SCRIPT%" %*
)
exit /b %ERRORLEVEL%

:pick_py
if defined AGENT_VIEW_PY exit /b 0
set "CAND=%~1"
set "EXT=%~x1"
if /i not "%EXT%"==".exe" if /i not "%EXT%"==".cmd" if /i not "%EXT%"==".bat" exit /b 0
if /i not "%CAND:\WindowsApps\=%"=="%CAND%" exit /b 0
set "AGENT_VIEW_PY=%CAND%"
exit /b 0
