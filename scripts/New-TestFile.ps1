[CmdletBinding()]
param (
    [Parameter()]
    [int]
    $Year = [datetime]::Now.Year,
    [Parameter()]
    [int]
    $Day = [datetime]::Now.Day
)

$dir = Split-Path -Path $Script:MyInvocation.MyCommand.Path
Write-Host $dir

$dd = "{0:00}" -f $Day

$temp = Get-Content "$($dir)/day-00.fs" -Raw
$temp = $temp -replace "{year}", $Year
$temp = $temp -replace "{day}", $dd

Out-File -FilePath "$($dir)/../$($Year)/day-$($dd).fs" -InputObject $temp  

    