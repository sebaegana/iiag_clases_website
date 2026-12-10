# Genera la versión web (diapositivas o página) y el PDF de una clase o actividad.
# Uso:  .\renderizar.ps1 202612_diapo01_fundamentos-ia-generativa.qmd
# Se renderiza un formato a la vez: juntos comparten la carpeta *_files y uno de los dos falla.
param([Parameter(Mandatory)][string]$Archivo)

# Las diapositivas declaran revealjs; las actividades, html.
$web = if (Select-String -Path $Archivo -Pattern '^\s+revealjs:' -Quiet) { 'revealjs' } else { 'html' }

foreach ($formato in $web, 'pdf') {
    quarto render $Archivo --to $formato
    if ($LASTEXITCODE -ne 0) { throw "Fallo el render a $formato" }
}
