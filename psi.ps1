$ErrorActionPreference = "Stop"
$Root = $PSScriptRoot
$SourceCheckout = Test-Path -LiteralPath (Join-Path $Root "build.sbt") -PathType Leaf
$LibDir = if ($SourceCheckout) {
  Join-Path $Root "modules\cli\target\universal\stage\lib"
} else {
  Join-Path (Split-Path -Parent $Root) "lib"
}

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

if ($SourceCheckout -and -not (Test-Path -LiteralPath $LibDir -PathType Container)) {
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

if (-not (Test-Path -LiteralPath $LibDir -PathType Container)) {
  throw "Psi libraries not found in $LibDir. Re-extract the distribution or rebuild the checkout."
}

$Java = Resolve-Java
$AppJar = Get-ChildItem -LiteralPath $LibDir -Filter "dev.psi.psi-cli-*.jar" -File | Select-Object -First 1
if (-not $AppJar) {
  throw "Psi application jar not found in $LibDir. Re-extract the distribution or run sbt psi-cli/stage."
}
$Classpath = Join-Path $LibDir "*"
$JavaOpts = @()
if ($env:JAVA_OPTS) { $JavaOpts += $env:JAVA_OPTS.Split(" ", [StringSplitOptions]::RemoveEmptyEntries) }
if ($env:PSI_OPTS) { $JavaOpts += $env:PSI_OPTS.Split(" ", [StringSplitOptions]::RemoveEmptyEntries) }

# Java expands the wildcard without listing every jar on the Windows command line.
& $Java @JavaOpts -cp $Classpath psi.cli.PsiMain @args
exit $LASTEXITCODE
