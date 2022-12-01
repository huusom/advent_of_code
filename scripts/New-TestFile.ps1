[CmdletBinding()]
param (
    [Parameter()]
    [int]
    $Year = [datetime]::Now.Year,
    [Parameter()]
    [int]
    $Day = [datetime]::Now.Day
)

$dd = "{0:00}" -f $Day

$temp = Get-Content .\scripts\day-00.fs -Raw
$temp = $temp -replace "{year}", $Year
$temp = $temp -replace "{day}", $dd

Out-File -FilePath ./$($Year)/day-$($dd).fs -InputObject $temp  

    