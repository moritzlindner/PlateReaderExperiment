# Tecan Experiment Browser

A small, independent Windows desktop tool for finding Tecan Spark experiments.
No R installation, external database server, or Python libraries are needed when
running the source with Python 3.10+ (including Tcl/Tk). Python 3.12 is a suitable
choice for Windows 10.

## Start

1. Download this directory from the PlateReaderExperiment repository (or clone the repository).
2. If you have Python installed, double-click **run_browser.bat**, or run
   `py -3 tecan_browser.py`.
3. Click **Add data folder** and choose the parent of the experiment folders:

       root/
         experiment_1/
           Database/
             ab123456-...db
           Export/
             xlsx/
               result.xlsx
         experiment_2/
           Database/
             cd123456-...db

   The browser checks exactly `root/<experiment>/Database/*.db`. It remembers
   your chosen root folders and refreshes the catalogue on startup.

4. Filter by user (the full account is available in the filter), date range,
   experiment name/search terms, well format, measurement type, single/kinetic
   acquisition, channels, or execution status. Click column headings to sort.
   When no channels are selected, the channel filter is inactive. Multiple
   channel selections can match all, any or exactly the selected channels.
5. Select an experiment to view programmed settings. **Read actual gain / Z**
   reads numeric measurement records on demand; this may take longer on large
   kinetic runs. **Open Excel** finds Excel exports and offers a choice if
   multiple are available. Double-click an experiment to open its folder.

## Portable executable

On a Windows computer with Python 3.12, run **build_windows.bat** (internet
access is needed once to install PyInstaller). The standalone executable is
written to `dist\TecanExperimentBrowser.exe`. The exe does not require Python
on the target computer. If building manually, use Python of the desired Windows
architecture (normally x64).

## Implementation and limitations

- Source databases are opened in SQLite read-only and query-only mode. The local
  catalogue and folder configuration reside in `%LOCALAPPDATA%\TecanExperimentBrowser`.
  Unchanged databases are not reparsed; the scanner checks file sizes and
  modification times including SQLite WAL/journal files.
- Each execution is displayed separately. Copies with the same execution GUID
  are deduplicated, preferring the latest modified available copy.
- Planned channels/plate format/measurement settings derive from method
  metadata; actual measured gain, Z-position, reading and cycle counts are
  separately queried on demand.
- Kinetic detection uses the KineticLoop method strip, not the workspace's
  transient open-kinetic flag. Execution status uses execution-scope event
  records, so an aborted run is not shown as finished just because data exist.
- Missing/corrupt or inaccessible databases are skipped and reported in **Scan log**.
  Only selected roots are displayed. No experiment data are sent anywhere.
- The parser has been checked against single-point GFP and kinetic GFP/mCherry
  Spark SQLite exports. Other instrument schema versions and imaging have not
  yet been validated using real files.

## Testing

From this directory:

    python -m unittest -v test_browser
    python tecan_browser.py --scan-only "D:\TecanData"

The second command prints metadata, errors and index statistics as JSON, without
opening the GUI. The unit test fixtures are synthetic and contain no user data.
