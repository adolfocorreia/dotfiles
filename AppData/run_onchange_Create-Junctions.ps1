$JUNCTIONS = @{
    "Zed" = @{
        Junction = "$env:APPDATA\Zed"
        Target   = "$env:USERPROFILE\.config\zed"
    }
}

ForEach ($name in $JUNCTIONS.Keys) {
    $junction = $JUNCTIONS[$name].Junction
    if (Test-Path -LiteralPath $junction) {
        continue
    }

    $target = $JUNCTIONS[$name].Target
    if (-not (Test-Path -LiteralPath $target -PathType Container)) {
        continue
    }

    $parent = Split-Path -Path $junction -Parent
    if (-not (Test-Path -LiteralPath $parent)) {
        New-Item -ItemType Directory -Path $parent -Force | Out-Null
    }

    try {
        New-Item -ItemType Junction -Path $junction -Target $target -ErrorAction Stop
    } catch {
        Write-Error "Failed to create junction '$name': $_"
    }
}
