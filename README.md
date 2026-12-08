# monograph-extractor

Command-line script that logs into [Monograph](https://app.monograph.com) and exports project, phase, and unbilled report data to dated CSV files.

## Requirements (Windows)

- **Windows 10 (version 1803+) or Windows 11**: Includes `curl.exe` (`C:\Windows\System32\curl.exe`), which the script uses for HTTP requests. Run `curl.exe --version` in PowerShell or Command Prompt to verify.
- **Babashka (`bb`)**: Standalone Clojure scripting runtime. No separate Java or Clojure installation is needed.

## Installation on Windows

### 1. Install Babashka

Choose one of the following options:

#### Option A: WinGet (PowerShell or Command Prompt)

```powershell
winget install -e --id Babashka.Babashka
```

Close and reopen your terminal window after installation, then verify:

```powershell
bb --version
```

#### Option B: Manual ZIP download

1. Go to [Babashka Releases](https://github.com/babashka/babashka/releases) and download the latest `babashka-<version>-windows-amd64.zip`.
2. Extract `bb.exe` from the archive.
3. Either add the folder containing `bb.exe` to your Windows `PATH`, or place `bb.exe` directly inside the `monograph-extractor` folder next to `monograph_extractor.clj`.

#### Option C: Scoop

```powershell
scoop bucket add scoop-clojure https://github.com/littleli/scoop-clojure
scoop install babashka
```

### 2. Get the script

With Git installed:

```powershell
git clone https://github.com/solussd/monograph-extractor.git
cd monograph-extractor
```

Without Git, click **Code > Download ZIP** at the top of the GitHub repository page, extract the ZIP file to a folder such as `C:\Users\<you>\Downloads\monograph-extractor`, and open PowerShell or Command Prompt in that folder.

## Running the Extractor

From the `monograph-extractor` folder in PowerShell or Command Prompt, run:

```powershell
bb monograph_extractor.clj
```

If you placed `bb.exe` directly in the `monograph-extractor` folder instead of adding it to `PATH`, run:

```powershell
.\bb.exe monograph_extractor.clj
```

The script runs through three steps:

1. Prompts for your Monograph email and password. Characters are visible while typing at the password prompt; set the environment variables below if you prefer not to type your password onscreen. Your Monograph account must have password login enabled.
2. Logs in and lists the available exports:
   ```text
   Available queries:
     1) gantt-phases — Active project phases (one row per phase)
     2) gantt-projects — Active projects (one row per project)
     3) project-billings — Unbilled report by phase (invoiced, planned, unbilled)

   Select query (number or name):
   ```
3. Fetches all pages for the selected query and writes a CSV file in the current folder.

### Using environment variables (optional)

Set `MONOGRAPH_EMAIL` and `MONOGRAPH_PASSWORD` to skip the email and password prompts.

In **PowerShell**:

```powershell
$env:MONOGRAPH_EMAIL = "you@example.com"
$env:MONOGRAPH_PASSWORD = "your-password"
bb monograph_extractor.clj
```

To also pass the query selection non-interactively in PowerShell:

```powershell
"gantt-projects" | bb monograph_extractor.clj
```

In **Command Prompt (`cmd.exe`)**:

```cmd
set MONOGRAPH_EMAIL=you@example.com
set MONOGRAPH_PASSWORD=your-password
bb monograph_extractor.clj
```

## Available Exports and Output Files

Each run writes a CSV file in the current working directory named `monograph-<query>-<YYYY-MM-DD>.csv`:

| Query | Output file | Contents |
|---|---|---|
| `gantt-phases` | `monograph-gantt-phases-YYYY-MM-DD.csv` | One row per phase across active projects, including project metadata, address, phase type and fee type, dates, role counts, hours, financials (`planned`, `logged`, `invoiced`, `paid`, `allocated`), and next incomplete milestone. |
| `gantt-projects` | `monograph-gantt-projects-YYYY-MM-DD.csv` | One row per active project with dates, hours planned and consumed, address, phase count, and summed phase budgets and financials. |
| `project-billings` | `monograph-project-billings-YYYY-MM-DD.csv` | One row per phase from Monograph's Unbilled report for active projects with unbilled totals as of today, including planned services, percent complete, invoiced, historical billed, unbilled, and write-offs. |

During login, the script creates `monograph-cookies.txt` in the current folder to hold the session cookie for GraphQL requests. Keep `monograph-cookies.txt` private and do not commit or share it.

## Troubleshooting

- **`'bb' is not recognized`**: Close and reopen PowerShell or Command Prompt after installing Babashka so the updated `PATH` takes effect, or run `.\bb.exe monograph_extractor.clj` from the folder containing `bb.exe`.
- **`Login failed`**: Verify your email and password at `https://app.monograph.com/login` using **Log in with password**. Accounts set up with Google or SSO login only must set a Monograph password first.
