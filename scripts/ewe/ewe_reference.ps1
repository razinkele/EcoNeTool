# ==============================================================================
# EwE reference outputs for an EwE model, from EwE's own engine
# ==============================================================================
# Loads a .ewemdb / .eweaccdb with EwECore.dll (Ecopath with Ecosim 6), runs
# Ecopath, then Ecosim scenario 1 for the scenario's own length, and writes one
# CSV row per living group: habitat area, biomass in habitat area, model-area
# biomass, EE, and Ecosim biomass at the first and last time step.
#
# Used to build tests/testthat/fixtures/ewe/*.csv, which the Rpath tests
# compare EcoNeTool's conversion and Ecosim runs against.
#
# Windows PowerShell 5.1 (EwECore is .NET Framework), 64-bit, EwE installed:
#   powershell -File scripts/ewe/ewe_reference.ps1 -Model <copy of model> -Out <csv>
# Work on a COPY of the model: EwE may write to the database when it loads.
# ==============================================================================
param(
    [Parameter(Mandatory = $true)][string]$Model,
    [Parameter(Mandatory = $true)][string]$Out,
    [string]$EweDir = "C:\Program Files\Ecopath with Ecosim 40 years 6.7.0.18865_64-bit"
)
$ErrorActionPreference = "Stop"
$Model = (Resolve-Path $Model).Path
$Out = [IO.Path]::GetFullPath($Out)
[Environment]::CurrentDirectory = $EweDir
Set-Location $EweDir
$asm = [Reflection.Assembly]::LoadFrom((Join-Path $EweDir "EwECore.dll"))
$core = New-Object EwECore.cCore
if (-not $core.LoadModel($Model)) { throw "EwE could not load $Model" }
if (-not $core.RunEcopath()) { throw "Ecopath failed" }

$rows = @()
for ($i = 1; $i -le $core.nLivingGroups; $i++) {
    $gi = $core.EcopathGroupInputs($i); $go = $core.EcopathGroupOutputs($i)
    $rows += [pscustomobject]@{
        group = $gi.Name.Trim(); area = $gi.Area; biomass_habitat = $go.BiomassArea
        biomass = $go.Biomass; ee = $go.EEOutput; sim_start = ""; sim_end = ""
    }
}
$scenario = ""
if ($core.nEcosimScenarios -ge 1 -and $core.LoadEcosimScenario(1)) {
    $scenario = $core.EcosimScenarios(1).Name
    if (-not $core.RunEcosim($null, $false)) { throw "Ecosim failed" }
    $n = $core.nEcosimTimeSteps
    for ($i = 1; $i -le $core.nLivingGroups; $i++) {
        $so = $core.EcosimGroupOutputs($i)
        $rows[$i - 1].sim_start = $so.Biomass(1); $rows[$i - 1].sim_end = $so.Biomass($n)
    }
}
$ver = $asm.GetName().Version.ToString()
$header = "# EwE $ver; model $(Split-Path $Model -Leaf); Ecosim scenario 1: '$scenario', $($core.nEcosimYears) years"
$core.CloseModel() | Out-Null
$csv = $rows | ConvertTo-Csv -NoTypeInformation
[IO.File]::WriteAllLines($Out, @($header) + $csv)
Write-Output "wrote $($rows.Count) groups to $Out"
