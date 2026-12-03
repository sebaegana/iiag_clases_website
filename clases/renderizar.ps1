# Genera diapositivas (HTML) y PDF de una clase.
# Uso:  .\renderizar.ps1 202606_diapo01_introduccion-y-contexto.qmd
# Se renderiza un formato a la vez: juntos comparten la carpeta *_files y uno de los dos falla.
param([Parameter(Mandatory)][string]$Archivo)

foreach ($formato in 'revealjs', 'pdf') {
    quarto render $Archivo --to $formato
    if ($LASTEXITCODE -ne 0) { throw "Fallo el render a $formato" }
}
