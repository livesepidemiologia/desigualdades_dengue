@echo off
setlocal
chcp 65001 >nul
title Etapa 115 - figuras do artigo
cd /d "%~dp0"
set "RT="
for %%D in ("%LOCALAPPDATA%\Programs\R\R-4.6.1" "%ProgramFiles%\R\R-4.6.1") do (
  if not defined RT if exist "%%~D\bin\x64\Rterm.exe" set "RT=%%~D\bin\x64\Rterm.exe"
  if not defined RT if exist "%%~D\bin\Rterm.exe" set "RT=%%~D\bin\Rterm.exe"
)
if not defined RT (echo ERRO: nao encontrei o R 4.6.1. Mande um print desta janela. & goto fim)
if not exist "115_figuras_finais.R" (echo ERRO: este arquivo precisa ficar na pasta desigualdades_dengue. & goto fim)
echo Leva alguns minutos. Nao clique dentro desta janela.
echo.
set /a FALHAS=0
if exist "resultados\conferencia_114\figuras_concluidas.txt" del "resultados\conferencia_114\figuras_concluidas.txt"
:rodar
"%RT%" --no-save --no-restore --no-echo --encoding=UTF-8 --file=115_figuras_finais.R
if exist "resultados\conferencia_114\figuras_concluidas.txt" goto pronto
set /a FALHAS+=1
echo O R parou. Tentativa %FALHAS% de 2.
if %FALHAS% GEQ 2 (echo Mande um print desta janela. & goto fim)
goto rodar
:pronto
echo.
echo TERMINOU. Mande um print desta janela.
:fim
echo.
pause
