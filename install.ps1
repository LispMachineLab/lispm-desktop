# install.ps1 --- install LispM on Windows 10/11, or bring it up to date
#
# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
#   irm https://lispm.ai/install.ps1 | iex
#
# Environment variables:
#   LISPM_HOME       where checkouts and user profile live (~/.lispm by default)
#   LISPM_EMACS_BIN  path to emacs.exe (GNU Emacs 30.1+)
#   LISPM_REF        optional git ref/branch/tag to check out
#   LISPM_OPEN       set to 0 to leave LispM closed at the end
#   LISPM_GITHUB_URL base GitHub URL (https://github.com by default)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$script:GithubUrl = if ($env:LISPM_GITHUB_URL) { $env:LISPM_GITHUB_URL.TrimEnd('/') } else { 'https://github.com' }
$script:Repositories = "$script:GithubUrl/LispMachineLab"
$script:SplitRepos = @('lispm-ui', 'lispm-kernel', 'lispm-agent', 'lispm-browser')

function Write-Say {
    param([string]$Message)
    Write-Host "==> $Message" -ForegroundColor White
}

function Write-Note {
    param([string]$Message)
    Write-Host "    $Message"
}

function Fail {
    param([string]$Message)
    Write-Error "LispM: $Message" -ErrorAction Continue
    exit 1
}

function Test-System {
    $arch = [System.Runtime.InteropServices.RuntimeInformation]::OSArchitecture.ToString()
    switch ($arch) {
        'X64'   { $script:Arch = 'x86_64' }
        'Arm64' { $script:Arch = 'aarch64' }
        default { Fail "LispM runs on x86_64 and arm64 Windows, not on $arch" }
    }
    $osVersion = [System.Environment]::OSVersion.Version
    if ($osVersion.Major -lt 10) {
        Fail "LispM requires Windows 10 or Windows 11 (found $osVersion)"
    }
}

function Refresh-ProcessPath {
    $machinePath = [System.Environment]::GetEnvironmentVariable('Path', 'Machine')
    $userPath = [System.Environment]::GetEnvironmentVariable('Path', 'User')
    $parts = @()
    if ($machinePath) { $parts += $machinePath }
    if ($userPath) { $parts += $userPath }
    if ($parts.Count -gt 0) {
        $env:PATH = ($parts -join ';')
    }
}

function Find-Git {
    $cmd = Get-Command git -ErrorAction SilentlyContinue
    if ($cmd) { return $cmd.Source }
    $candidates = @(
        (Join-Path $env:ProgramFiles 'Git\cmd\git.exe'),
        (Join-Path $env:ProgramFiles 'Git\bin\git.exe'),
        (Join-Path $env:LOCALAPPDATA 'Programs\Git\cmd\git.exe')
    )
    foreach ($candidate in $candidates) {
        if ($candidate -and (Test-Path -LiteralPath $candidate)) {
            return $candidate
        }
    }
    return $null
}

function Ensure-Git {
    $git = Find-Git
    if (-not $git) {
        $winget = Get-Command winget -ErrorAction SilentlyContinue
        if (-not $winget) {
            Fail "git is not installed and winget is unavailable; install Git for Windows from https://git-scm.com/download/win"
        }
        Write-Say "Installing Git for Windows with winget"
        & $winget.Source install -e --id Git.Git --accept-package-agreements --accept-source-agreements
        if ($LASTEXITCODE -ne 0) {
            Fail "winget could not install Git.Git"
        }
        Refresh-ProcessPath
        $git = Find-Git
        if (-not $git) {
            Fail "git was installed but could not be found on PATH; restart PowerShell and run this again"
        }
    }
    $script:GitExe = $git
}

function Test-EmacsVersionOk {
    param([string]$EmacsPath)
    if (-not $EmacsPath -or -not (Test-Path -LiteralPath $EmacsPath)) {
        return $false
    }
    try {
        $out = (& $EmacsPath --version 2>$null) -join "`n"
        if ($LASTEXITCODE -eq 0 -and $out -match 'GNU Emacs (\d+)\.(\d+)') {
            $major = [int]$Matches[1]
            $minor = [int]$Matches[2]
            return ($major -gt 30 -or ($major -eq 30 -and $minor -ge 1))
        }
        return $false
    } catch {
        return $false
    }
}

function Find-Emacs {
    if ($env:LISPM_EMACS_BIN) {
        if (Test-EmacsVersionOk $env:LISPM_EMACS_BIN) {
            return (Resolve-Path -LiteralPath $env:LISPM_EMACS_BIN).Path
        }
        Fail "LISPM_EMACS_BIN ($($env:LISPM_EMACS_BIN)) is not GNU Emacs 30.1 or later"
    }

    $candidates = New-Object System.Collections.Generic.List[string]
    $cmd = Get-Command emacs.exe -ErrorAction SilentlyContinue
    if ($cmd) { $candidates.Add($cmd.Source) }
    $cmdPlain = Get-Command emacs -ErrorAction SilentlyContinue
    if ($cmdPlain -and $cmdPlain.Source -like '*.exe') { $candidates.Add($cmdPlain.Source) }

    $globs = @(
        (Join-Path $env:ProgramFiles 'Emacs\*\bin\emacs.exe'),
        (Join-Path $env:ProgramFiles 'Emacs\*\*\bin\emacs.exe'),
        (Join-Path $env:ProgramFiles 'Emacs\bin\emacs.exe'),
        (Join-Path $env:ProgramFiles 'GNU Emacs\*\bin\emacs.exe'),
        (Join-Path $env:ProgramFiles 'GNU Emacs\bin\emacs.exe'),
        (Join-Path $env:LOCALAPPDATA 'Programs\Emacs\*\bin\emacs.exe'),
        (Join-Path $env:LOCALAPPDATA 'Programs\Emacs\bin\emacs.exe'),
        (Join-Path $env:LOCALAPPDATA 'Microsoft\WinGet\Packages\GNU.Emacs*\*\bin\emacs.exe'),
        (Join-Path $env:LOCALAPPDATA 'Microsoft\WinGet\Packages\GNU.Emacs*\bin\emacs.exe'),
        (Join-Path $env:LOCALAPPDATA 'Microsoft\WinGet\Links\emacs.exe'),
        (Join-Path $env:USERPROFILE 'scoop\apps\emacs\current\bin\emacs.exe'),
        (Join-Path $env:USERPROFILE 'scoop\shims\emacs.exe'),
        'C:\ProgramData\chocolatey\lib\emacs*\tools\bin\emacs.exe',
        'C:\ProgramData\chocolatey\bin\emacs.exe',
        'C:\msys64\ucrt64\bin\emacs.exe',
        'C:\msys64\mingw64\bin\emacs.exe'
    )
    foreach ($glob in $globs) {
        foreach ($match in (Get-Item -Path $glob -ErrorAction SilentlyContinue)) {
            $candidates.Add($match.FullName)
        }
    }

    foreach ($candidate in ($candidates | Select-Object -Unique)) {
        if (Test-EmacsVersionOk $candidate) {
            return $candidate
        }
    }
    return $null
}

function Ensure-Emacs {
    $emacs = Find-Emacs
    if (-not $emacs) {
        $winget = Get-Command winget -ErrorAction SilentlyContinue
        if (-not $winget) {
            Fail "GNU Emacs 30.1+ is not installed and winget is unavailable; install GNU Emacs from https://www.gnu.org/software/emacs/download.html"
        }
        Write-Say "Installing GNU Emacs with winget"
        & $winget.Source install -e --id GNU.Emacs --accept-package-agreements --accept-source-agreements
        if ($LASTEXITCODE -ne 0) {
            Fail "winget could not install GNU.Emacs"
        }
        Refresh-ProcessPath
        $emacs = Find-Emacs
        if (-not $emacs) {
            Fail "GNU Emacs 30.1+ was installed but could not be found; set LISPM_EMACS_BIN to emacs.exe and run this again"
        }
    }
    $script:EmacsExe = $emacs
    $emacsDir = Split-Path -Parent $emacs
    $runEmacs = Join-Path $emacsDir 'runemacs.exe'
    $script:RunEmacsExe = if (Test-Path -LiteralPath $runEmacs) { $runEmacs } else { $emacs }
}

function Settle-Places {
    $homeDir = if ($env:LISPM_HOME) { $env:LISPM_HOME } else { Join-Path $env:USERPROFILE '.lispm' }
    New-Item -ItemType Directory -Force -Path $homeDir | Out-Null
    $script:LispmHome = (Resolve-Path -LiteralPath $homeDir).Path
    $script:SysDir = Join-Path $script:LispmHome 'sys'
    $script:UserDir = Join-Path $script:LispmHome 'user'
    $script:DesktopDir = Join-Path $script:SysDir 'lispm-desktop'
    New-Item -ItemType Directory -Force -Path $script:SysDir, $script:UserDir | Out-Null
}

function Normalize-PathForMatch {
    param([string]$PathValue)
    return ($PathValue -replace '\\', '/').TrimEnd('/').ToLowerInvariant()
}

function Test-LispmRunning {
    $userNorm = Normalize-PathForMatch $script:UserDir
    $desktopNorm = Normalize-PathForMatch $script:DesktopDir
    try {
        $procs = Get-CimInstance Win32_Process -Filter "Name LIKE 'emacs%.exe' OR Name = 'runemacs.exe'" -ErrorAction SilentlyContinue
    } catch {
        return $false
    }
    foreach ($proc in $procs) {
        $cmdLine = $proc.CommandLine
        if (-not $cmdLine) { continue }
        $normCmd = ($cmdLine -replace '\\', '/').ToLowerInvariant()
        if ($normCmd.Contains("--init-directory=$userNorm") -or
            $normCmd.Contains("--init-directory=""$userNorm""") -or
            $normCmd.Contains("--init-directory=$desktopNorm") -or
            $normCmd.Contains("--init-directory=""$desktopNorm""")) {
            return $true
        }
    }
    return $false
}

function Assert-NotRunning {
    if (Test-LispmRunning) {
        Fail "LispM is running: quit it, then run this again"
    }
}

function Write-Utf8Lf {
    param(
        [string]$Path,
        [string]$Content
    )
    $lf = $Content -replace "`r`n", "`n"
    $utf8NoBom = New-Object System.Text.UTF8Encoding($false)
    [System.IO.File]::WriteAllText($Path, $lf, $utf8NoBom)
}

function Install-BootWatchdog {
    $src = Join-Path $script:SysDir 'lispm-desktop\lisp\lispm-desktop-watchdog.el'
    if (-not (Test-Path -LiteralPath $src)) {
        return
    }
    $dest = Join-Path $script:UserDir 'lispm-watchdog.el'
    $tmp = Join-Path $script:UserDir ('.watchdog.' + [System.Guid]::NewGuid().ToString('N'))
    Copy-Item -LiteralPath $src -Destination $tmp -Force
    Move-Item -LiteralPath $tmp -Destination $dest -Force
}

function Write-UserShim {
    param(
        [string]$ShimFile,
        [string]$ShimTarget,
        [string]$ShimTitle
    )
    $managedMarker = ';; Managed by LispM install.ps1'
    if (Test-Path -LiteralPath $ShimFile) {
        $existing = Get-Content -LiteralPath $ShimFile -Raw -ErrorAction SilentlyContinue
        if ($existing -and -not ($existing.Contains(';; Managed by LispM install.'))) {
            return
        }
    }
    $baseName = Split-Path -Leaf $ShimFile
    if ($baseName -eq 'early-init.el') {
        $content = @"
;;; $baseName --- $ShimTitle -*- lexical-binding: t; -*-
$managedMarker -- put your own configuration in personal.el.
(let* ((profile (file-name-directory (or load-file-name buffer-file-name)))
       (watchdog (expand-file-name "lispm-watchdog.el" profile)))
  (when (file-readable-p watchdog)
    (load watchdog nil 'nomessage)
    (when (fboundp 'lispm-watchdog-early-init)
      (lispm-watchdog-early-init profile)))
  (unless (bound-and-true-p lispm-watchdog-recovery-active)
    (condition-case err
        (load (expand-file-name "$ShimTarget" profile) nil 'nomessage)
      (error
       (when (fboundp 'lispm-watchdog-report-startup-failure)
         (lispm-watchdog-report-startup-failure (error-message-string err) profile))
       (setq lispm-watchdog-recovery-active t
             lispm-watchdog--recovery-reason (error-message-string err))))))
"@ + "`n"
    } elseif ($baseName -eq 'init.el') {
        $content = @"
;;; $baseName --- $ShimTitle -*- lexical-binding: t; -*-
$managedMarker -- put your own configuration in personal.el.
(let ((profile (file-name-directory (or load-file-name buffer-file-name))))
  (if (bound-and-true-p lispm-watchdog-recovery-active)
      (when (fboundp 'lispm-watchdog-enter-recovery-mode)
        (lispm-watchdog-enter-recovery-mode))
    (condition-case err
        (load (expand-file-name "$ShimTarget" profile) nil 'nomessage)
      (error
       (when (fboundp 'lispm-watchdog-report-startup-failure)
         (lispm-watchdog-report-startup-failure (error-message-string err) profile))
       (setq lispm-watchdog-recovery-active t
             lispm-watchdog--recovery-reason (error-message-string err))
       (when (fboundp 'lispm-watchdog-enter-recovery-mode)
         (lispm-watchdog-enter-recovery-mode))))))
"@ + "`n"
    } else {
        $content = @"
;;; $baseName --- $ShimTitle -*- lexical-binding: t; -*-
$managedMarker -- put your own configuration in personal.el.
(load (expand-file-name "$ShimTarget"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)
"@ + "`n"
    }
    Write-Utf8Lf -Path $ShimFile -Content $content
}

function Prepare-UserDir {
    Install-BootWatchdog
    Write-UserShim -ShimFile (Join-Path $script:UserDir 'early-init.el') `
                   -ShimTarget '../sys/lispm-desktop/early-init.el' `
                   -ShimTitle 'LispM user profile early-init'
    Write-UserShim -ShimFile (Join-Path $script:UserDir 'init.el') `
                   -ShimTarget '../sys/lispm-desktop/init.el' `
                   -ShimTitle 'LispM user profile init'
}

function Get-LatestRelease {
    param([string]$RepoName)
    $url = "$script:Repositories/$RepoName.git"
    $isBeta = ($env:LISPM_CHANNEL -eq 'beta')
    if ($isBeta) {
        $lines = & $script:GitExe -c versionsort.suffix=- ls-remote --tags --refs --sort=-v:refname $url 'v*' 2>$null
    } else {
        $lines = & $script:GitExe ls-remote --tags --refs --sort=-v:refname $url 'v*' 2>$null
    }
    if ($LASTEXITCODE -ne 0 -or -not $lines) {
        return $null
    }
    $pattern = if ($isBeta) { 'refs/tags/(v[0-9]+\.[0-9]+\.[0-9]+(?:-beta\.(?:0|[1-9][0-9]*))?)$' } else { 'refs/tags/(v[0-9]+\.[0-9]+\.[0-9]+)$' }
    foreach ($line in $lines) {
        if ($line -match $pattern) {
            return $Matches[1]
        }
    }
    return $null
}

function Fetch-Project {
    param([string]$RepoName)
    $dir = Join-Path $script:SysDir $RepoName
    $url = "$script:Repositories/$RepoName.git"
    $ref = if ($env:LISPM_REF) { $env:LISPM_REF } else { Get-LatestRelease $RepoName }

    if (Test-Path -LiteralPath (Join-Path $dir '.git')) {
        & $script:GitExe -C $dir config core.autocrlf false 2>$null | Out-Null
        $hasUpstream = $true
        & $script:GitExe -C $dir rev-parse -q --verify '@{upstream}' 2>$null | Out-Null
        if ($LASTEXITCODE -ne 0) { $hasUpstream = $false }
        if (-not $hasUpstream) {
            return
        }
        $dirty = & $script:GitExe -C $dir status --porcelain --untracked-files=no 2>$null
        if ($dirty) {
            Write-Note "$RepoName has local changes, so it was left as it is"
            return
        }
        if (-not $ref) {
            & $script:GitExe -c core.autocrlf=false -C $dir fetch -q 2>$null
            if ($LASTEXITCODE -eq 0) {
                & $script:GitExe -c core.autocrlf=false -C $dir merge -q --ff-only --no-autostash --no-overwrite-ignore '@{upstream}' 2>$null
            }
            if ($LASTEXITCODE -ne 0) {
                Write-Note "$RepoName has changes of its own, so it was left as it is"
            }
        } else {
            & $script:GitExe -c core.autocrlf=false -C $dir fetch -q origin $ref 2>$null
            if ($LASTEXITCODE -eq 0) {
                & $script:GitExe -C $dir merge-base --is-ancestor FETCH_HEAD HEAD 2>$null
                if ($LASTEXITCODE -ne 0) {
                    & $script:GitExe -c core.autocrlf=false -C $dir merge -q --ff-only --no-autostash --no-overwrite-ignore FETCH_HEAD 2>$null
                    if ($LASTEXITCODE -ne 0) {
                        Write-Note "$RepoName has changes of its own, so it was left as it is"
                    }
                }
            } else {
                Write-Note "$RepoName could not be fetched, so it was left as it is"
            }
        }
        return
    }

    if (Test-Path -LiteralPath $dir) {
        Fail "$dir is in the way: move it, then run this again"
    }

    if (-not $ref) {
        & $script:GitExe -c core.autocrlf=false clone -q --depth 1 $url $dir
        if ($LASTEXITCODE -ne 0) {
            Fail "could not clone $RepoName"
        }
    } else {
        & $script:GitExe -c core.autocrlf=false clone -q --depth 1 --branch $ref $url $dir
        if ($LASTEXITCODE -ne 0) {
            Fail "could not clone $RepoName ($ref)"
        }
        & $script:GitExe -C $dir remote set-branches origin main 2>$null | Out-Null
        & $script:GitExe -c core.autocrlf=false -C $dir fetch -q origin main 2>$null | Out-Null
        & $script:GitExe -c core.autocrlf=false -C $dir checkout -q -B main 2>$null | Out-Null
        & $script:GitExe -C $dir branch -q --set-upstream-to=origin/main main 2>$null | Out-Null
    }
    & $script:GitExe -C $dir config core.autocrlf false 2>$null | Out-Null
}

function Fetch-Projects {
    Write-Say "Fetching LispM into $script:LispmHome"
    Fetch-Project 'lispm-desktop'
    foreach ($repo in $script:SplitRepos) {
        Fetch-Project $repo
    }
}

function Install-Packages {
    Write-Say "Installing LispM's Emacs packages (a few minutes the first time)"
    $logFile = Join-Path $script:LispmHome 'install.log'
    Write-Utf8Lf -Path $logFile -Content ''

    $userPosix = $script:UserDir -replace '\\', '/'
    $desktopPosix = $script:DesktopDir -replace '\\', '/'
    $earlyInit = "$desktopPosix/early-init.el"
    $initFile = "$desktopPosix/init.el"
    $lispDir = "$desktopPosix/lisp"

    $emacsArgs = @(
        '--batch',
        "--init-directory=$userPosix",
        '-l', $earlyInit,
        '--eval', '(when package-enable-at-startup (package-activate-all))',
        '-L', $lispDir,
        '-l', 'lispm-desktop-deps',
        '-f', 'lispm-desktop-deps-batch-progress',
        '--eval', "(setq user-init-file (expand-file-name (symbol-name 'init.el) user-emacs-directory))",
        '-l', $initFile,
        '-f', 'lispm-desktop-store-install-defaults-batch'
    )

    $prevPreference = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try {
        & $script:EmacsExe @emacsArgs 2>&1 | ForEach-Object {
            $line = $_.ToString()
            if ($line.StartsWith('LISPM-PACKAGE ')) {
                Write-Note $line.Substring('LISPM-PACKAGE '.Length)
            } else {
                Add-Content -LiteralPath $logFile -Value $line -Encoding UTF8
            }
        }
        $exitCode = $LASTEXITCODE
    } finally {
        $ErrorActionPreference = $prevPreference
    }

    if ($exitCode -ne 0) {
        if (Test-Path -LiteralPath $logFile) {
            Get-Content -LiteralPath $logFile -Tail 20 | ForEach-Object { Write-Error $_ -ErrorAction Continue }
        }
        Fail "the packages could not all be installed; the whole log is in $logFile"
    }
}

function Fetch-Terminals {
    Write-Say "Fetching LispM's terminals"
    $termLog = Join-Path $script:LispmHome 'terminal.log'
    $desktopPosix = $script:DesktopDir -replace '\\', '/'
    $lispDir = "$desktopPosix/lisp"
    $prevPreference = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try {
        & $script:EmacsExe -Q --batch -L $lispDir -l lispm-desktop-term `
            -f lispm-desktop-term-batch-download *> $termLog
        if ($LASTEXITCODE -ne 0) {
            Write-Note "They could not be fetched (see $termLog); LispM tries again at its next start."
        }
    } finally {
        $ErrorActionPreference = $prevPreference
    }
}

function Install-Launcher {
    $binDir = Join-Path $env:LOCALAPPDATA 'Programs\LispM'
    New-Item -ItemType Directory -Force -Path $binDir | Out-Null
    $script:LauncherCmd = Join-Path $binDir 'lispm.cmd'

    $cmdBody = @"
@echo off
setlocal
chcp 65001 >nul
set "LISPM_USE_CONSOLE="
set "LISPM_FIRST=%~1"
if /I "%LISPM_FIRST%"=="-nw" set "LISPM_USE_CONSOLE=1"
if /I "%LISPM_FIRST%"=="--no-window-system" set "LISPM_USE_CONSOLE=1"
if /I "%LISPM_FIRST%"=="--batch" set "LISPM_USE_CONSOLE=1"
if /I "%LISPM_FIRST%"=="--version" set "LISPM_USE_CONSOLE=1"
if /I "%LISPM_FIRST%"=="--help" set "LISPM_USE_CONSOLE=1"
if not defined LISPM_USE_CONSOLE goto :gui
"$($script:EmacsExe)" --init-directory="$($script:UserDir)" %*
exit /b %ERRORLEVEL%
:gui
start "" "$($script:RunEmacsExe)" --init-directory="$($script:UserDir)" %*
"@
    $crlf = ($cmdBody -replace "`r`n", "`n") -replace "`n", "`r`n"
    $utf8NoBom = New-Object System.Text.UTF8Encoding($false)
    [System.IO.File]::WriteAllText($script:LauncherCmd, $crlf + "`r`n", $utf8NoBom)

    $userPath = [System.Environment]::GetEnvironmentVariable('Path', 'User')
    $entries = if ($userPath) { $userPath -split ';' | Where-Object { $_ } } else { @() }
    $binNorm = $binDir.TrimEnd('\').ToLowerInvariant()
    $alreadyOnPath = $false
    foreach ($entry in $entries) {
        if ($entry.TrimEnd('\').ToLowerInvariant() -eq $binNorm) {
            $alreadyOnPath = $true
            break
        }
    }
    if (-not $alreadyOnPath) {
        $newPath = if ($userPath) { "$userPath;$binDir" } else { $binDir }
        [System.Environment]::SetEnvironmentVariable('Path', $newPath, 'User')
        $env:PATH = "$env:PATH;$binDir"
        Write-Note "Added $binDir to your user PATH."
    }
}

function Install-StartMenuShortcut {
    $programsDir = Join-Path $env:APPDATA 'Microsoft\Windows\Start Menu\Programs'
    if (-not (Test-Path -LiteralPath $programsDir)) {
        New-Item -ItemType Directory -Force -Path $programsDir | Out-Null
    }
    $shortcutPath = Join-Path $programsDir 'LispM.lnk'
    try {
        $shell = New-Object -ComObject WScript.Shell
        $shortcut = $shell.CreateShortcut($shortcutPath)
        $shortcut.TargetPath = $script:RunEmacsExe
        $shortcut.Arguments = "--init-directory=`"$($script:UserDir)`""
        $shortcut.WorkingDirectory = $env:USERPROFILE
        $shortcut.Description = 'LispM Desktop on GNU Emacs'
        $shortcut.Save()
    } catch {
        Write-Note "Could not create Start Menu shortcut at ${shortcutPath}: $_"
    }
}

function Main {
    Test-System
    Ensure-Git
    Ensure-Emacs
    Settle-Places
    Assert-NotRunning
    Prepare-UserDir
    Fetch-Projects
    Install-BootWatchdog
    Install-Packages
    Fetch-Terminals
    Install-Launcher
    Install-StartMenuShortcut
    Write-Say "LispM is installed"
    if ($env:LISPM_OPEN -ne '0') {
        Write-Note "Opening LispM now; next time, open it from the Start Menu, or run lispm."
        Start-Process -FilePath $script:RunEmacsExe -ArgumentList "--init-directory=`"$($script:UserDir)`""
    } else {
        Write-Note "Open it from the Start Menu, or run lispm (lispm -nw in a terminal)."
    }
}

Main
