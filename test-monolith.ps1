# Builds javaHeclib locally, then runs the monolith tests against it.
# -MonolithDir: monolith checkout; defaults to the sibling hec-monolith directory.
# -Configuration: native build configuration, Debug (default) or Release.
# Example: .\test-monolith.ps1 -MonolithDir C:\project\hec-monolith -Configuration Release
param(
    [string]$MonolithDir = (Join-Path (Split-Path $PSScriptRoot -Parent) 'hec-monolith'),
    [ValidateSet('Debug', 'Release')]
    [string]$Configuration = 'Debug'
)

$ErrorActionPreference = 'Stop'
$MonolithDir = (Resolve-Path -LiteralPath $MonolithDir).Path
$gradleWrapper = Join-Path $MonolithDir 'gradlew.bat'
if (!(Test-Path -LiteralPath $gradleWrapper -PathType Leaf)) {
    throw "Monolith Gradle wrapper not found: $gradleWrapper"
}

$nativeBuildDir = Join-Path $PSScriptRoot 'build'
& cmake -S $PSScriptRoot -B $nativeBuildDir
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

& cmake --build $nativeBuildDir --config $Configuration --target javaHeclib
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }

$nativeLibraryDir = Join-Path $nativeBuildDir "heclib/javaHeclib/$Configuration"
Push-Location -LiteralPath $MonolithDir
try {
    & $gradleWrapper ':hec-monolith:test' "-PlocalJavaHeclibDir=$nativeLibraryDir"
    $testExitCode = $LASTEXITCODE
    Write-Host "Test report: $(Join-Path $MonolithDir 'hec-monolith/build/reports/tests/test/index.html')"
} finally {
    Pop-Location
}
exit $testExitCode
