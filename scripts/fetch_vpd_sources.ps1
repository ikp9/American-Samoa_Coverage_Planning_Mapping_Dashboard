$ErrorActionPreference = 'Stop'
$taskRoot = Split-Path -Parent $PSScriptRoot
$taskCache = Join-Path $taskRoot 'data/vpd/raw'
New-Item -ItemType Directory -Force -Path $taskCache | Out-Null
$taskCensus = 'https://www2.census.gov/programs-surveys/decennial/2020'
$taskSources = [ordered]@{
  'as2020.dhc.zip' = "$taskCensus/data/island-areas/american-samoa/demographic-and-housing-characteristics-file/as2020.dhc.zip"
  'as2020.h1.dhc.zip' = "$taskCensus/data/island-areas/american-samoa/demographic-and-housing-characteristics-file/as2020.h1.dhc.zip"
  'matrix.xlsx' = "$taskCensus/technical-documentation/island-areas-tech-docs/dhc/2020-iac-dhc-american-samoa-table-matrix.xlsx"
  'geo_layout.xlsx' = "$taskCensus/technical-documentation/island-areas-tech-docs/dhc/2020-iac-dhc-geographic-header-record-as-cnmi-guam.xlsx"
  'places.zip' = 'https://www2.census.gov/geo/tiger/TIGER2020/PLACE/tl_2020_60_place.zip'
  'places_cartographic.zip' = 'https://www2.census.gov/geo/tiger/GENZ2020/shp/cb_2020_60_place_500k.zip'
  'spc_population_2020.tif' = 'https://pacificdata.org/data/dataset/88eb6392-c134-4736-b204-6de34a775166/resource/f03ee67f-8d8a-4cb6-a05b-f0f09b898577/download/ASM_Pop_Grid_2020'
  'spc_population_README.txt' = 'https://pacificdata.org/data/dataset/88eb6392-c134-4736-b204-6de34a775166/resource/63081e26-bc81-44d4-b8a6-6c3c1df9a41f/download/ASM_Pop_Grid_2020_README'
}
foreach ($taskEntry in $taskSources.GetEnumerator()) {
  $taskDestination = Join-Path $taskCache $taskEntry.Key
  if (!(Test-Path -LiteralPath $taskDestination)) {
    Invoke-WebRequest -Uri $taskEntry.Value -OutFile "$taskDestination.download"
    Move-Item -LiteralPath "$taskDestination.download" -Destination $taskDestination -Force
  }
  Write-Output $taskEntry.Key
}
$taskSources.GetEnumerator() | ForEach-Object {
  $taskFile = Get-Item -LiteralPath (Join-Path $taskCache $_.Key)
  [pscustomobject]@{file=$_.Key; url=$_.Value; retrieved_utc=$taskFile.LastWriteTimeUtc.ToString('o'); sha256=(Get-FileHash -LiteralPath $taskFile.FullName -Algorithm SHA256).Hash}
} | Export-Csv -NoTypeInformation -Path (Join-Path $taskCache 'downloads.csv')
