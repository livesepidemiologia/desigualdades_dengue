@echo off
setlocal
chcp 65001 >nul
title Etapa 114 - conferencia das analises
cd /d "%~dp0"
set "RT="
for %%D in ("%LOCALAPPDATA%\Programs\R\R-4.6.1" "%ProgramFiles%\R\R-4.6.1") do (
  if not defined RT if exist "%%~D\bin\x64\Rterm.exe" set "RT=%%~D\bin\x64\Rterm.exe"
  if not defined RT if exist "%%~D\bin\Rterm.exe" set "RT=%%~D\bin\Rterm.exe"
)
if not defined RT (echo ERRO: nao encontrei o R 4.6.1. Mande um print desta janela. & goto fim)
if not exist "114_reproduzir_analises_finais.R" (echo ERRO: este arquivo precisa ficar na pasta desigualdades_dengue. & goto fim)
echo Usando: %RT%
echo Pode levar algumas horas. Nao feche e nao clique dentro desta janela.
echo Se o R cair, ele volta sozinho de onde parou.
echo.
set "ETAPA114_UM_POR_VEZ=1"
set "OMP_NUM_THREADS=1"
set /a FALHAS=0
if exist "resultados\conferencia_114\concluido.txt" del "resultados\conferencia_114\concluido.txt"
:rodar
"%RT%" --no-save --no-restore --no-echo --encoding=UTF-8 --file=114_reproduzir_analises_finais.R
set "COD=%ERRORLEVEL%"
if exist "resultados\conferencia_114\concluido.txt" goto pronto
if "%COD%"=="10" (set /a FALHAS=0 & goto rodar)
set /a FALHAS+=1
echo.
echo O R parou (codigo %COD%). Tentativa %FALHAS% de 5.
if %FALHAS% GEQ 5 (echo Parou 5 vezes no mesmo ponto. Mande um print desta janela. & goto fim)
goto rodar
:pronto
echo.
echo TERMINOU. Mande um print desta janela.
:fim
echo.
pause
