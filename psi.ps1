$ErrorActionPreference = "Stop"
$Root = Split-Path -Parent $MyInvocation.MyCommand.Path
$StageHome = Join-Path $Root "modules\cli\target\universal\stage"
$LibDir = Join-Path $StageHome "lib"

function Resolve-Java {
  $candidates = @()
  if ($env:JAVA_HOME) {
    $candidates += (Join-Path $env:JAVA_HOME "bin\java.exe")
    $candidates += (Join-Path $env:JAVA_HOME "bin\java")
  }
  $cmd = Get-Command java -ErrorAction SilentlyContinue
  if ($cmd) { $candidates += $cmd.Source }
  foreach ($java in $candidates) {
    if (Test-Path -LiteralPath $java) { return $java }
  }
  throw "java not found on PATH. Install JDK 21+ (sbt 1.11+ is needed for the first build)."
}

if (-not (Test-Path -LiteralPath $LibDir)) {
  if (-not (Get-Command sbt -ErrorAction SilentlyContinue)) {
    throw "sbt not found on PATH. Install sbt 1.11+ and JDK 21+."
  }
  Push-Location $Root
  try {
    & sbt -batch psi-cli/stage
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
  } finally {
    Pop-Location
  }
}

if (-not (Test-Path -LiteralPath $LibDir)) {
  throw "Failed to build psi. Expected jars in $LibDir"
}

$Java = Resolve-Java
$Jars = @(Get-ChildItem -LiteralPath $LibDir -Filter *.jar | ForEach-Object { $_.FullName })
if ($Jars.Count -eq 0) {
  throw "No jars in $LibDir"
}
$Classpath = $Jars -join [IO.Path]::PathSeparator
$JavaOpts = @()
if ($env:JAVA_OPTS) { $JavaOpts += $env:JAVA_OPTS.Split(" ", [StringSplitOptions]::RemoveEmptyEntries) }
if ($env:PSI_OPTS) { $JavaOpts += $env:PSI_OPTS.Split(" ", [StringSplitOptions]::RemoveEmptyEntries) }

# Prefer a direct java launch so paths like C:\Users\Name(work)\... work.
# The native-packager .bat treats ')' as a block delimiter.
& $Java @JavaOpts -cp $Classpath psi.cli.PsiMain @args
exit $LASTEXITCODE
