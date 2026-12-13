# When OneDrive folder backup is active, the $PROFILE variable resolves to
# $env:OneDrive\Documents\PowerShell\Microsoft.PowerShell_profile.ps1 instead of
# $env:USERPROFILE\Documents\PowerShell\Microsoft.PowerShell_profile.ps1.
# In order to simplify the chezmoi setup, simply create a link from the OneDrive
# file to the default location.

# Warn about LanguageMode (e.g. audit mode in version 7.4.0)
# Reference: https://github.com/PowerShell/PowerShell/issues/20768
if ($ExecutionContext.SessionState.LanguageMode -ne "FullLanguage") {
  Write-Warning "PowerShell language mode is not set to FullLanguage!"
  $ExecutionContext.SessionState.LanguageMode = "FullLanguage"
}

# Warn about pwsh telemetry
if ([System.Environment]::GetEnvironmentVariable("POWERSHELL_TELEMETRY_OPTOUT", "User") -NE 1) {
  Write-Warning "POWERSHELL_TELEMETRY_OPTOUT environment variable not enabled!"
}

# Warn about environment variables not being set
@(
"EDITOR",
"HOME",
"XDG_CONFIG_HOME"
) | ForEach-Object {
  if (-Not [System.Environment]::GetEnvironmentVariable($_, "User")) {
    Write-Warning "$_ environment variable not set!"
  }
}

# My TMP path
$tmp = "$env:TMP\tmp"
if (-Not (Test-Path $tmp)) {
  New-Item -ItemType Directory $tmp
  (Get-Item $tmp).Attributes = "ReadOnly, Directory"
  Add-Content "$tmp\desktop.ini" -Value "[.ShellClassInfo]"
  Add-Content "$tmp\desktop.ini" -Value "IconResource=C:\WINDOWS\System32\SHELL32.dll,238"
  (Get-Item "$tmp\desktop.ini").Attributes = "Hidden, System, Archive"
}

# Set default encoding as UTF-8
# Reference: https://stackoverflow.com/questions/49476326/displaying-unicode-in-powershell/49481797
$OutputEncoding = [Console]::InputEncoding = [Console]::OutputEncoding = New-Object System.Text.UTF8Encoding

# Set proxy credentials
[System.Net.WebRequest]::DefaultWebProxy.Credentials = [System.Net.CredentialCache]::DefaultNetworkCredentials

# Update PATH environment variable
Function Update-Path {
  $env:PATH = [System.Environment]::GetEnvironmentVariable("PATH","User") + ";" + [System.Environment]::GetEnvironmentVariable("PATH","Machine")
}
Update-Path

# Install the PSFzf module (https://github.com/kelleyma49/PSFzf) using the command "Install-Module PSFzf"
Import-Module PSFzf

# Install the CommandNotFound module using the command "Install-PSResource -Name Microsoft.WinGet.CommandNotFound"
Import-Module -Name Microsoft.WinGet.CommandNotFound



## PSReadLine configuration

Set-PSReadLineOption -EditMode Vi
Set-PSReadLineOption -HistorySavePath (Join-Path (Split-Path $PROFILE) "Microsoft.PowerShell_history.txt")

# Enable bash style completion
Set-PSReadLineKeyHandler -Key Tab -Function Complete
Remove-PSReadLineKeyHandler -Chord Shift+Tab

# Enable emacs/readline style mappings on insert mode
# References:
# - https://docs.microsoft.com/en-us/powershell/module/psreadline/about/about_psreadline
# - https://en.wikipedia.org/wiki/GNU_Readline#Editing_modes
Set-PSReadLineKeyHandler -Key Ctrl+b -Function BackwardChar
Set-PSReadLineKeyHandler -Key Ctrl+f -Function ForwardChar
Set-PSReadLineKeyHandler -Key Alt+b  -Function BackwardWord
Set-PSReadLineKeyHandler -Key Alt+f  -Function ForwardWord
Set-PSReadLineKeyHandler -Key Ctrl+a -Function BeginningOfLine
Set-PSReadLineKeyHandler -Key Ctrl+e -Function EndOfLine
Set-PSReadLineKeyHandler -Key Ctrl+h -Function BackwardDeleteChar
Set-PSReadLineKeyHandler -Key Ctrl+d -Function DeleteCharOrExit
Set-PSReadLineKeyHandler -Key Ctrl+w -Function BackwardDeleteWord
Set-PSReadLineKeyHandler -Key Alt+d  -Function DeleteWord
Set-PSReadLineKeyHandler -Key Ctrl+u -Function BackwardDeleteInput
Set-PSReadLineKeyHandler -Key Ctrl+k -Function DeleteToEnd
Set-PSReadLineKeyHandler -Key Ctrl+p -Function HistorySearchBackward
Set-PSReadLineKeyHandler -Key Ctrl+n -Function HistorySearchForward
Set-PSReadLineKeyHandler -Key Ctrl+m -Function ValidateAndAcceptLine
Set-PSReadLineKeyHandler -Key Ctrl+y -Function Paste
Set-PSReadLineKeyHandler -Key Ctrl+_ -Function Undo

# Enable fish style prediction
# Reference: https://devblogs.microsoft.com/powershell/announcing-psreadline-2-1-with-predictive-intellisense
Set-PSReadLineOption -PredictionSource HistoryAndPlugin
Set-PSReadLineOption -HistorySearchCursorMovesToEnd
Set-PSReadLineKeyHandler -Key UpArrow -Function HistorySearchBackward
Set-PSReadLineKeyHandler -Key DownArrow -Function HistorySearchForward
# Set-PSReadLineKeyHandler -Key Ctrl+f -Function AcceptSuggestion
# Set-PSReadLineKeyHandler -Key Alt+f -Function AcceptNextSuggestionWord

# Increase color contrast of shell elements
# Escape code references:
# - https://en.wikipedia.org/wiki/ANSI_escape_code
# - https://docs.microsoft.com/en-us/windows/console/console-virtual-terminal-sequences
# - https://docs.microsoft.com/en-us/powershell/module/psreadline/set-psreadlineoption
# - https://upload.wikimedia.org/wikipedia/commons/1/15/Xterm_256color_chart.svg
Set-PSReadLineOption -Colors @{
  "Operator"         = "`e[37m"
  "Parameter"        = "`e[37m"
  "InlinePrediction" = "`e[38;5;244m"
}

# Use cursor shape to display vi mode changes
# References:
# - https://docs.microsoft.com/en-us/powershell/module/psreadline/set-psreadlineoption#example-6--use-vimodechangehandler-to-display-vi-mode-changes
# - https://terminalguide.namepad.de/seq/csi_sq_t_space
# - https://invisible-island.net/xterm/ctlseqs/ctlseqs.html
# - https://github.com/microsoft/terminal/pull/7379
Function OnViModeChange {
  if ($args[0] -eq 'Command') {
    # Set the cursor to a blinking block
    Write-Host -NoNewLine "`e[1 q"
  } else {
    # Set the cursor to a blinking underline
    Write-Host -NoNewLine "`e[3 q"
  }
}
Set-PSReadLineOption -ViModeIndicator Script -ViModeChangeHandler $Function:OnViModeChange
OnViModeChange

# Search paths
Set-PsFzfOption -PSReadlineChordProvider Ctrl+t
# Search command history
Set-PsFzfOption -PSReadlineChordReverseHistory Ctrl+r
# Search directories and set location
Set-PsFzfOption -PSReadlineChordSetLocation Alt+c
# Search arguments in command history
Set-PsFzfOption -PSReadlineChordReverseHistoryArgs Alt+a
# fzf options
$env:FZF_DEFAULT_OPTS = "--cycle --layout=reverse --border --height=90% --preview-window=wrap --marker='*'"
$env:FZF_CTRL_R_OPTS  = "--scheme=history"
# Enable 'fkill' alias for Invoke-FuzzyKillProcess
Set-PsFzfOption -EnableAliasFuzzyKillProcess
# Uses the fd command instead of OS specific file and directory commands
Set-PsFzfOption -EnableFd



# Delete default Powershell aliases that conflict with shell commands
# - https://docs.microsoft.com/en-us/powershell/scripting/learn/compatibility-aliases

# Useful PowerShell command:
# - Get-Command: gets all commands installed on computer including cmdlets, aliases,
#                functions, filters, scripts and applications
#   - Use "(Get-Command <function>).Definition" to see the function's definition
# - Get-Alias: gets the aliases in the current session
# - pwsh -NoProfile: open PowerShell with default profile

@(
"cat",
"cp",
"diff",
"echo",
"kill",
"ls",
"man",
"mount",
"mv",
"ps",
"pwd",
"r",
"rm",
"rmdir",
"sleep",
"sort",
"tee"
) | ForEach-Object { if (Test-Path Alias:$_) { Remove-Alias -Force -Name $_ } }


Function ls (
    [string[]] [Parameter(ValueFromRemainingArguments)] $rest
  ) {
  # Hacky attempt to handle wildcard expansion by PS shell:
  # exa expects unix-shell-like expansion before it is launched
  # (see https://github.com/eza-community/eza/issues/337)
  if ($($rest.Length) -gt 0) {
      $regular = ($rest | Where-Object { $_ -notmatch '[*\?]+' })
      $expanded = ($rest | Where-Object { $_ -match '[*\?]+' } | Get-Item -ErrorAction SilentlyContinue | ForEach-Object { $_.Name })
  }
  & eza $regular $expanded
}
Function ll { ls -l  @args }
Function la { ls -la @args }

Function mkdir { & mkdir.exe $args }


# Create other shell aliases and functions

Function Invoke-Explorer { & explorer . }
Set-Alias -Name "e." -Value Invoke-Explorer
Set-Alias -Name e -Value explorer
Set-Alias -Name trash -Value recycle-bin
Function vi { & nvim --clean $args }
Function pipx { & python $env:APPS\pipx\pipx.pyz $args }
Function ipython { & python -m IPython --profile=vi $args }


# Change directory when exiting yazi

Function y {
  $tmp = (New-TemporaryFile).FullName
  yazi @args --cwd-file="$tmp"
  $cwd = Get-Content -Path $tmp -Encoding UTF8
  if ($cwd -and $cwd -ne $PWD.Path -and (Test-Path -LiteralPath $cwd -PathType Container)) {
    Set-Location -LiteralPath (Resolve-Path -LiteralPath $cwd).Path
  }
  Remove-Item -Path $tmp
}


# Create directory junction or file hard link (without admin rights)

Function New-Link (
    [Parameter(Mandatory=$true)] [String] $link,
    [Parameter(Mandatory=$true)] [String] $real) {
  if (Test-Path $real -PathType Container) {
    # Create directory junction (must be on the same computer)
    cmd /C mklink /J $link.Replace("/", "\") $real.Replace("/", "\")
  } else {
    # Create file hard link (must be on the same volume)
    cmd /C mklink /H $link.Replace("/", "\") $real.Replace("/", "\")
  }
}

Function Test-Command ([Parameter(Mandatory=$true)] [String] $cmd) {
  return [bool] (Get-Command -ErrorAction SilentlyContinue $cmd)
}



# Load scoop-search

Invoke-Expression $(& scoop-search --hook)



# Load direnv

if (Test-Command "direnv") {
  Invoke-Expression "$(direnv hook pwsh)"
}



# Load Starship

Function Invoke-Starship-PreCommand {
  # Make Starship change terminal window title
  # Reference: https://github.com/starship/starship/pull/3115
  $CurrentWorkingDirectory = Split-Path -Path (Get-Location) -Leaf
  $CurrentWorkingProcess = (Get-Process -Id $PID).ProcessName
  $Host.UI.RawUI.WindowTitle = "$CurrentWorkingProcess | $CurrentWorkingDirectory"

  # Open new Windows Terminal tab/pane in the same directory
  # References:
  # - https://docs.microsoft.com/en-us/windows/terminal/tutorials/new-tab-same-directory
  # - https://github.com/microsoft/terminal/issues/3158
  $Host.UI.Write("`e]9;9;$pwd`a")

  # Open new WezTerm tab/pane in the same directory
  # References:
  # - https://wezterm.org/shell-integration.html
  $CurrentWorkingPath = (Get-Location).Path -Replace "\\", "/"
  $Host.UI.Write("`e]7;file://${env:COMPUTERNAME}/${CurrentWorkingPath}`a")
}

Invoke-Expression $(& starship init powershell)



# Load zoxide

# Echo selected path
$env:_ZO_ECHO = 1

Invoke-Expression (& { (zoxide init --hook pwd powershell | Out-String) } )
