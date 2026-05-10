@echo off
setlocal enabledelayedexpansion

set DATA_DIR=C:\work\haskell\pms-local\work\ai-agent-diff-patch\test\data
set PASS=0
set FAIL=0

call :run tc-add-1
call :run tc-add-2
call :run tc-add-3
call :run tc-del-1
call :run tc-del-2
call :run tc-del-3
call :run tc-mod-1
call :run tc-mod-2
call :run tc-mod-3
call :run tc-mix-1
call :run tc-mix-2
call :run tc-mix-3
call :run tc-add-multi-1
call :run tc-add-multi-2
call :run tc-add-multi-3
call :run tc-del-multi-1
call :run tc-del-multi-2
call :run tc-del-multi-3
call :run tc-mod-multi-1
call :run tc-mod-multi-2
call :run tc-mod-multi-3
call :run tc-mix-multi-1
call :run tc-mix-multi-2
call :run tc-mix-multi-3
call :run TC-LG-01

echo.
echo ========================================
echo PASS: %PASS%  /  FAIL: %FAIL%
echo ========================================
endlocal
goto :eof

:run
set TC=%1
set DIR=%DATA_DIR%\%TC%
set OK=1

aa-diff "%DIR%\01_old.txt" "%DIR%\02_new.txt" > "%DIR%\03_diff_result.txt"
if errorlevel 1 ( echo [FAIL] %TC% - diff failed & set OK=0 & goto :done )

aa-patch "%DIR%\01_old.txt" "%DIR%\03_diff_result.txt" > "%DIR%\04_patch_result.txt"
if errorlevel 1 ( echo [FAIL] %TC% - patch failed & set OK=0 & goto :done )

aa-diff "%DIR%\02_new.txt" "%DIR%\04_patch_result.txt" > "%DIR%\05_verify_diff.txt"
if errorlevel 1 ( echo [FAIL] %TC% - verify diff failed & set OK=0 & goto :done )

for %%S in ("%DIR%\05_verify_diff.txt") do set SZ=%%~zS
if %SZ% NEQ 0 ( echo [FAIL] %TC% - verify diff not empty ^(%SZ% bytes^) & set OK=0 & goto :done )

echo [PASS] %TC%

:done
if %OK%==1 ( set /a PASS+=1 ) else ( set /a FAIL+=1 )
goto :eof
