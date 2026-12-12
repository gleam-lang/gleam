$ErrorActionPreference = "Stop"

$PackageName = "$PACKAGE_NAME_FROM_GLEAM"
$ReleaseVersion = "$RELEASE_VERSION_FROM_GLEAM"
$BaseDirectory = $PSScriptRoot
$ScriptCommand = $args[0]

$CodePath = Join-Path -Path $BaseDirectory -ChildPath "\*\ebin" -Resolve
$BootPath = Join-Path -Path $BaseDirectory -ChildPath "releases\$ReleaseVersion\$PackageName"

function Run {
  erl `
    -boot $BootPath `
    -boot_var RELEASE_ROOT $BaseDirectory `
    -noshell `
    -extra $args
}

function Shell {
  erl -pa $CodePath
}

switch ($ScriptCommand) {
  "run" {
    Run $args[1..($args.Length - 1)]
  }
  "shell" {
    Shell
  }
  default {
    Write-Host "usage:"
    Write-Host "  entrypoint.ps1 `$COMMAND"
    Write-Host ""
    Write-Host "commands:"
    Write-Host "  run    Boot the release"
    Write-Host "  shell  Run an Erlang shell with the release code on the path"
    exit 1
  }
}
