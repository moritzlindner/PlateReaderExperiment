"""Small, read-only Tecan experiment browser; Python 3.10+ standard library."""
from __future__ import annotations

import argparse
import contextlib
import datetime as dt
import json
import os
from pathlib import Path
import queue
import re
import sqlite3
import subprocess
import sys
import threading
import tkinter as tk
from tkinter import filedialog, messagebox, ttk

VERSION = "0.1.0"
CACHE_VERSION = 1
ALL = "(All)"
MEASUREMENTS = {
    "Absorbance": "Absorbance", "AbsorbanceScan": "Absorbance scan",
    "AbsorbanceForCuvetteApp": "Absorbance",
    "AbsorbanceScanForCuvetteApp": "Absorbance scan",
    "Luminescence": "Luminescence", "LuminescenceEnhanced": "Luminescence",
    "LuminescenceScan": "Luminescence scan", "LuminescenceMultiColor": "Luminescence",
    "LuminescenceAlpha": "Alpha luminescence",
    "FluorescenceIntensity": "Fluorescence intensity",
    "FluorescenceIntensityScan": "Fluorescence scan",
    "FluorescenceIntensityTimeResolved": "Time-resolved fluorescence",
    "FluorescenceIntensityInjectAndRead": "Fluorescence intensity",
    "FluorescencePolarization": "Fluorescence polarization",
    "FluorescenceImaging": "Fluorescence imaging",
    "FluorescenceImaging3D": "Fluorescence imaging (3D)",
    "CellCounting": "Cell counting", "CellConfluence": "Cell confluence",
    "ZPositionScan": "Z-position scan", "WellTemperature": "Well temperature",
}
SETTING_NAMES = {
    "Mode": "Read mode", "ExcitationMode": "Excitation mode",
    "ExcitationWavelength": "Excitation wavelength",
    "ExcitationBandwidth": "Excitation bandwidth",
    "EmissionMode": "Emission mode", "EmissionWavelength": "Emission wavelength",
    "EmissionBandwidth": "Emission bandwidth",
    "CalculatedGainPercentValueKey": "Gain setting",
    "HeadLabelHeaderAreaNumberOfFlashesLabelKey": "Flashes",
    "IntegrationTime": "Integration time", "LagTimeKey": "Lag time",
    "SettleTime": "Settle time", "ZPositionKey": "Z-position setting",
    "ZPositionTypeKey": "Z-position mode",
    "HeadLabelHeaderAreaMRWCircleFilledLabelKey": "In-well grid",
    "HeadLabelHeaderAreaMRWBorderLabelKey": "In-well border",
}
VALUE_NAMES = {
    "FIBottomKey": "Bottom", "FITopKey": "Top",
    "FromWellKey": "From reference well", "AsLabelKey": "As channel",
    "FIGainModeOptimalUnitKey": "Optimal",
}


def data_home():
    return Path(os.environ.get("LOCALAPPDATA") or Path.home() / ".local" / "share") / "TecanExperimentBrowser"


def path_key(path):
    return os.path.normcase(os.path.abspath(os.fspath(path)))


def ordered(values):
    return sorted(set(v for v in values if v), key=str.casefold)


def readonly(path):
    uri = Path(path).absolute().as_uri()
    # SQLite accepts a UNC path with an empty file-URI authority.
    if uri.startswith("file://") and not uri.startswith("file:///"):
        uri = "file:////" + uri[len("file://"):]
    con = sqlite3.connect(uri + "?mode=ro", uri=True, timeout=2)
    con.row_factory = sqlite3.Row
    con.execute("PRAGMA query_only=ON")
    return con


def optional(con, sql, args=()):
    """Missing optional tables/columns in earlier/newer instrument versions."""
    try:
        return con.execute(sql, args).fetchall()
    except sqlite3.OperationalError as exc:
        if "no such table" in str(exc) or "no such column" in str(exc):
            return []
        raise


def inspect_database(path):
    """One catalogue item per execution; return planned metadata, not raw data."""
    path = Path(path).absolute()
    folder = path.parent.parent
    with contextlib.closing(readonly(path)) as con:
        con.execute("BEGIN")
        executions = con.execute("""
            SELECT e.Id, e.ObjectId, e.CreatedAt, e.CreatedByUser,
                   e.MethodSnapshotId, m.MethodName, w.Name AS ExperimentName,
                   w.ObjectId AS WorkspaceGuid, w.CompletedAt
            FROM Execution e JOIN MethodSnapshot m ON m.Id=e.MethodSnapshotId
            JOIN Workspace w ON w.Id=m.WorkspaceId ORDER BY e.Id
        """).fetchall()
        result = []
        for ex in executions:
            eid, mid = ex["Id"], ex["MethodSnapshotId"]
            strips = con.execute("""
                SELECT s.Id, t.Name FROM Strip s JOIN StripType t ON t.Id=s.StripTypeId
                WHERE s.MethodSnapshotId=? ORDER BY s.StripIndex,s.Id
            """, (mid,)).fetchall()
            strip_types = {s["Id"]: s["Name"] for s in strips}
            kinds = ordered(MEASUREMENTS[t] for t in strip_types.values() if t in MEASUREMENTS)
            kinetic = "KineticLoop" in strip_types.values()
            labels = con.execute("""
                SELECT d.Id, d.StripId, d.OutputName
                FROM DataLabel d JOIN Strip s ON s.Id=d.StripId
                WHERE s.MethodSnapshotId=? ORDER BY d.LabelIndex,d.Id
            """, (mid,)).fetchall()
            # Do not mistake processed data labels or the ChannelType lookup for
            # acquisition channels. For unrecognised strips, preserve label names.
            channels = ordered(d["OutputName"] for d in labels
                               if strip_types.get(d["StripId"]) in MEASUREMENTS)
            if not channels:
                channels = ordered(d["OutputName"] for d in labels)
            imaging_channels = optional(con, """
                SELECT DISTINCT ac.ChannelLabelName AS Name
                FROM FluorescenceImagingAcquisitionStrip f
                JOIN Strip s ON s.Id=f.StripId
                JOIN AcquisitionChannelSetting ac ON ac.AcquisitionSettingId=f.AcquisitionSettingId
                WHERE s.MethodSnapshotId=?
            """, (mid,))
            channels = ordered(channels + [i["Name"] for i in imaging_channels])
            plates = con.execute("""
                SELECT h.Id, p.Name, p.Rows, p.Columns,
                       (SELECT count(*) FROM SelectedWell w WHERE w.SampleHolderStripId=h.Id) AS Selected
                FROM SampleHolderStrip h JOIN Strip s ON s.Id=h.StripId
                JOIN PlateDefinition p ON p.Id=h.PlateDefintionId
                WHERE s.MethodSnapshotId=? ORDER BY h.PlateIndex,h.Id
            """, (mid,)).fetchall()
            formats = sorted(set(p["Rows"] * p["Columns"] for p in plates))
            events = optional(con, """
                SELECT st.Name, e.CreatedAt FROM ExecutionEvent e
                JOIN ScopeType sc ON sc.Id=e.ScopeTypeId AND sc.Name='Execution'
                JOIN StateType st ON st.Id=e.StateTypeId
                WHERE e.ExecutionId=? ORDER BY e.CreatedAt DESC,e.Id DESC LIMIT 1
            """, (eid,))
            status = events[0]["Name"] if events else "Unknown"
            # Workspace.CompletedAt is not proof of success.
            end = events[0]["CreatedAt"] if events and status in ("Finished","Aborted","Failed","Stopped","Cancelled","Canceled","Error") else ""
            settings_rows = optional(con, """
                SELECT ss.StripId, ss.LabelName, ss.SettingName, ss.Value, ss.Unit
                FROM StripSummary ss JOIN Strip s ON s.Id=ss.StripId
                WHERE s.MethodSnapshotId=? ORDER BY ss.StripId,ss.Id
            """, (mid,))
            settings = [dict(s) for s in settings_rows]
            names = {}
            for d in labels:
                names.setdefault(d["StripId"], []).append(d["OutputName"])
            groups = {str(sid): ", ".join(ordered(names.get(sid, []))) or strip_types[sid]
                      for sid in strip_types}
            result.append(dict(
                guid=str(ex["ObjectId"] or f'{ex["WorkspaceGuid"]}:{eid}'),
                execution_id=eid, path=str(path), folder=str(folder),
                name=ex["ExperimentName"] or folder.name, method=ex["MethodName"] or "",
                user=ex["CreatedByUser"] or "Unknown", date=ex["CreatedAt"] or "",
                completed=end or "", acquisition="Kinetic" if kinetic else "Single time point",
                status=status, formats=formats, plate_names=ordered(p["Name"] for p in plates),
                selected_wells=sum(p["Selected"] for p in plates),
                kinds=kinds or ["Other / unknown"], channels=channels,
                settings=settings, groups=groups,
            ))
        return result


def actual_settings(item):
    """Optional on-demand query; never scans raw measurements during indexing."""
    with contextlib.closing(readonly(item["path"])) as con:
        rows = optional(con, """
            SELECT d.OutputName AS Channel, count(*) AS Readings,
                   count(DISTINCT r.CycleIndex) AS Cycles,
                   min(m.Gain) AS GainMin, max(m.Gain) AS GainMax,
                   min(m.ZPosition) AS ZMin, max(m.ZPosition) AS ZMax
            FROM MeasurementResult m JOIN ResultContext r ON r.Id=m.ResultContextId
            JOIN DataLabel d ON d.Id=m.DataLabelId WHERE r.ExecutionId=?
            GROUP BY d.Id ORDER BY d.LabelIndex,d.Id
        """, (item["execution_id"],))
        return [dict(row) for row in rows]


def discover(root):
    """Only root/experiment/Database/*.db. Do not recurse into exports/images."""
    root = Path(root)
    with os.scandir(root) as experiments:
        for exp in experiments:
            if not exp.is_dir():
                continue
            folder = Path(exp.path) / "Database"
            try:
                with os.scandir(folder) as databases:
                    for db in databases:
                        if db.name.lower().endswith(".db") and db.is_file():
                            yield Path(db.path).absolute()
            except FileNotFoundError:
                continue


def signature(path):
    stats = []
    for p in (path, Path(str(path) + "-wal"), Path(str(path) + "-journal")):
        try:
            s = p.stat()
            stats.extend((s.st_size, s.st_mtime_ns))
        except FileNotFoundError:
            stats.extend((None, None))
    return json.dumps([CACHE_VERSION, stats])


def dedup(items):
    # A copied DB can appear in more than one selected root; prefer the
    # most recently modified available copy (then a stable path ordering).
    unique = {}
    for item in sorted(items, key=lambda x: (x.get("_mtime", 0), x["path"])):
        unique[item["guid"]] = item
    return list(unique.values())


def scan_roots(roots, cache_path, notify=lambda msg: None, force=False):
    """Index metadata in a separate local catalogue, reusing unchanged files."""
    cache_path = Path(cache_path)
    cache_path.parent.mkdir(parents=True, exist_ok=True)
    items, errors = [], []
    seen = set()
    counts = dict(files=0, read=0, cached=0)
    with contextlib.closing(sqlite3.connect(cache_path)) as cache:
        cache.execute("""CREATE TABLE IF NOT EXISTS files (
            path TEXT PRIMARY KEY, signature TEXT NOT NULL, payload TEXT NOT NULL
        )""")
        for root in roots:
            try:
                for path in discover(root):
                    key = path_key(path)
                    if key in seen:
                        continue
                    seen.add(key)
                    counts["files"] += 1
                    try:
                        sig = signature(path)
                        previous = None if force else cache.execute(
                            "SELECT payload FROM files WHERE path=? AND signature=?", (key,sig)
                        ).fetchone()
                        if previous:
                            data = json.loads(previous[0])
                            counts["cached"] += 1
                        else:
                            data = inspect_database(path)
                            # Avoid caching a snapshot if the instrument changed
                            # the database during the read.
                            if signature(path) == sig:
                                cache.execute("REPLACE INTO files VALUES (?,?,?)",
                                              (key,sig,json.dumps(data,ensure_ascii=False)))
                            counts["read"] += 1
                        for item in data:
                            item["_mtime"] = path.stat().st_mtime_ns
                        items.extend(data)
                    except (OSError, sqlite3.Error, ValueError, KeyError) as exc:
                        errors.append(f"{path}: {exc}")
                    if counts["files"] % 20 == 0:
                        notify(f'Scanned {counts["files"]} databases…')
            except OSError as exc:
                errors.append(f"{root}: {exc}")
        cache.commit()
    return dedup(items), errors, counts


def user_name(user):
    return user.rsplit("\\", 1)[-1]


def matches(item, *, search="", user=ALL, plate=ALL, kind=ALL, acquisition=ALL,
            status=ALL, channels=(), channel_mode="All selected", date_from="", date_to=""):
    haystack = " ".join([item["name"],item["method"],item["user"],item["folder"],
                         *item["channels"],*item["plate_names"],*item["kinds"]]).casefold()
    if any(word not in haystack for word in search.casefold().split()):
        return False
    if user != ALL and user != item["user"]:
        return False
    if plate != ALL and plate not in [f"{f}-well" for f in item["formats"]]:
        return False
    if kind != ALL and kind not in item["kinds"]:
        return False
    if acquisition != ALL and acquisition != item["acquisition"]:
        return False
    if status != ALL and status != item["status"]:
        return False
    wanted, actual = set(channels), set(item["channels"])
    if wanted:
        if channel_mode == "Any selected" and not wanted & actual:
            return False
        if channel_mode == "Exactly selected" and wanted != actual:
            return False
        if channel_mode == "All selected" and not wanted <= actual:
            return False
    day = item["date"][:10]
    return not ((date_from and day < date_from) or (date_to and day > date_to))


def config_read(path):
    try:
        value = json.loads(path.read_text(encoding="utf-8"))
        return [str(p) for p in value.get("roots", []) if isinstance(p,str)]
    except (OSError, ValueError, AttributeError):
        return []


def config_write(path, roots):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps({"roots": roots}, indent=2), encoding="utf-8")
    tmp.replace(path)


def excel_files(item):
    folder = Path(item["folder"])
    exports = folder / "Export"
    base = exports if exports.is_dir() else folder
    return sorted((p for p in base.rglob("*")
                   if p.is_file() and p.suffix.lower() in {".xlsx",".xlsm",".xls"}
                   and not p.name.startswith("~$")), key=lambda p:p.stat().st_mtime, reverse=True)


def open_path(path):
    if not Path(path).exists():
        raise FileNotFoundError(path)
    if os.name == "nt":
        os.startfile(str(path))
    elif sys.platform == "darwin":
        subprocess.Popen(["open", str(path)])
    else:
        subprocess.Popen(["xdg-open", str(path)])


def detail_text(item):
    lines = [
        item["name"], f'Method: {item["method"]}',
        f'User: {item["user"]}    |    Status: {item["status"]}',
        f'Start: {item["date"]}    |    End: {item["completed"] or "Unknown"}',
        f'Plate: {", ".join(item["plate_names"]) or "Unknown"}    |    Selected wells: {item["selected_wells"]}',
        f'Acquisition: {item["acquisition"]}    |    Channels: {", ".join(item["channels"]) or "None listed"}',
        f'Database: {item["path"]}', "", "PROGRAMMED MEASUREMENT SETTINGS",
    ]
    last = None
    for setting in item["settings"]:
        group = item["groups"].get(str(setting["StripId"]), str(setting["StripId"]))
        key = setting["SettingName"] or setting["LabelName"] or "Setting"
        if group != last:
            lines.extend(["",group])
            last = group
        value = str(setting["Value"] or "")
        unit = str(setting["Unit"] or "")
        # Preserve raw values where no translation exists, including vendor keys.
        value = VALUE_NAMES.get(value,value)
        unit = VALUE_NAMES.get(unit,unit)
        if unit == "?":
            unit = ""
        lines.append(f'  {SETTING_NAMES.get(key,key)}: {value} {unit}'.rstrip())
    if not item["settings"]:
        lines.append("No stored strip summary.")
    return "\n".join(lines)


class Browser:
    columns = (
        ("date","Date",140),("name","Experiment",280),("user","User",90),
        ("formats","Plate",70),("channels","Channels",190),("kinds","Measurement",145),
        ("acquisition","Acquisition",106),("status","Status",75),
    )

    def __init__(self, window, home, initial_roots=()):
        self.window, self.home = window, Path(home)
        self.config = self.home / "config.json"
        self.roots = list(dict.fromkeys([*config_read(self.config),*initial_roots]))
        self.items, self.visible, self.errors = [], {}, []
        self.messages = queue.Queue()
        self.busy = False
        self.sort_column, self.descending = "date", True
        self.selected = None
        self.filter_job = None
        window.title(f"Tecan Experiment Browser {VERSION}")
        window.geometry("1350x800")
        window.minsize(890,580)
        self.style = ttk.Style(window)
        self.style.configure("Treeview",rowheight=25)
        self.style.configure("Title.TLabel",font=("Segoe UI",15,"bold"))
        self.build()
        self.window.after(80,self.poll)
        self.root_label()
        if self.roots:
            self.refresh()
        else:
            self.status_text.set("Add the root folder containing your experiment folders.")

    def build(self):
        outer = ttk.Frame(self.window,padding=10)
        outer.pack(fill="both",expand=True)
        toolbar = ttk.Frame(outer)
        toolbar.pack(fill="x",pady=(0,8))
        ttk.Label(toolbar,text="Tecan Experiment Browser",style="Title.TLabel").pack(side="left")
        self.add_button = ttk.Button(toolbar,text="Add data folder",command=self.add_root)
        self.manage_button = ttk.Button(toolbar,text="Manage folders",command=self.manage_roots)
        self.refresh_button = ttk.Button(toolbar,text="Refresh",command=self.refresh)
        for button in (self.add_button,self.manage_button,self.refresh_button):
            button.pack(side="left",padx=(8,0))
        self.roots_text=tk.StringVar()
        ttk.Label(toolbar,textvariable=self.roots_text).pack(side="left",padx=8)
        self.errors_button=ttk.Button(toolbar,text="Scan log",command=self.show_errors)
        self.errors_button.pack(side="right")

        body = ttk.Panedwindow(outer,orient="horizontal")
        body.pack(fill="both",expand=True)
        sidebar=ttk.Frame(body,padding=(0,2,10,2),width=248)
        main=ttk.Panedwindow(body,orient="vertical")
        body.add(sidebar,weight=0)
        body.add(main,weight=1)
        self.vars={k:tk.StringVar(value=ALL) for k in ("user","plate","kind","acquisition","status")}
        self.vars.update({k:tk.StringVar() for k in ("search","date_from","date_to")})
        self.vars["channel_mode"]=tk.StringVar(value="All selected")
        self.combos={}
        ttk.Label(sidebar,text="Search").pack(anchor="w")
        ttk.Entry(sidebar,textvariable=self.vars["search"]).pack(fill="x",pady=(2,7))
        for key,label in (("user","User (account)"),("plate","Well format"),("kind","Measurement type"),
                          ("acquisition","Acquisition"),("status","Status")):
            ttk.Label(sidebar,text=label).pack(anchor="w")
            combo=ttk.Combobox(sidebar,textvariable=self.vars[key],state="readonly",values=(ALL,),width=24)
            combo.pack(fill="x",pady=(2,6))
            self.combos[key]=combo
        ttk.Label(sidebar,text="Date range (YYYY-MM-DD)").pack(anchor="w")
        dateframe=ttk.Frame(sidebar)
        dateframe.pack(fill="x",pady=(2,6))
        ttk.Entry(dateframe,textvariable=self.vars["date_from"],width=12).pack(side="left",fill="x",expand=True)
        ttk.Label(dateframe,text=" – ").pack(side="left")
        ttk.Entry(dateframe,textvariable=self.vars["date_to"],width=12).pack(side="left",fill="x",expand=True)
        ttk.Label(sidebar,text="Channels (select one or more)").pack(anchor="w")
        ttk.Combobox(sidebar,textvariable=self.vars["channel_mode"],state="readonly",
                     values=("All selected","Any selected","Exactly selected")).pack(fill="x",pady=2)
        chframe=ttk.Frame(sidebar)
        chframe.pack(fill="both",expand=True,pady=(2,3))
        self.channels=tk.Listbox(chframe,selectmode="multiple",exportselection=False,height=5)
        chscroll=ttk.Scrollbar(chframe,orient="vertical",command=self.channels.yview)
        self.channels.configure(yscrollcommand=chscroll.set)
        self.channels.pack(side="left",fill="both",expand=True)
        chscroll.pack(side="right",fill="y")
        self.channels.bind("<<ListboxSelect>>",lambda _:self.schedule_filter())
        ttk.Button(sidebar,text="Clear filters",command=self.clear_filters).pack(fill="x",pady=(4,0))
        for var in self.vars.values():
            var.trace_add("write",lambda *args:self.schedule_filter())

        listing=ttk.Frame(main)
        main.add(listing,weight=3)
        tableframe=ttk.Frame(listing)
        tableframe.pack(fill="both",expand=True)
        self.tree=ttk.Treeview(tableframe,columns=[c[0] for c in self.columns],show="headings",selectmode="browse")
        for key,title,width in self.columns:
            self.tree.heading(key,text=title,command=lambda k=key:self.sort(k))
            self.tree.column(key,width=width,minwidth=60,stretch=key in ("name","channels"))
        vs=ttk.Scrollbar(tableframe,orient="vertical",command=self.tree.yview)
        hs=ttk.Scrollbar(tableframe,orient="horizontal",command=self.tree.xview)
        self.tree.configure(yscrollcommand=vs.set,xscrollcommand=hs.set)
        self.tree.grid(row=0,column=0,sticky="nsew")
        vs.grid(row=0,column=1,sticky="ns")
        hs.grid(row=1,column=0,sticky="ew")
        tableframe.rowconfigure(0,weight=1)
        tableframe.columnconfigure(0,weight=1)
        self.tree.tag_configure("Aborted",foreground="#9f410d")
        self.tree.bind("<<TreeviewSelect>>",self.selection_changed)
        self.tree.bind("<Double-1>",lambda _:self.open_folder())

        detail=ttk.Frame(main,padding=(0,5,0,0))
        main.add(detail,weight=2)
        actions=ttk.Frame(detail)
        actions.pack(fill="x",pady=(0,5))
        ttk.Label(actions,text="Experiment details").pack(side="left")
        self.folder_button=ttk.Button(actions,text="Open folder",command=self.open_folder)
        self.excel_button=ttk.Button(actions,text="Open Excel",command=self.open_excel)
        self.actual_button=ttk.Button(actions,text="Read actual gain / Z",command=self.read_actual)
        for b in (self.folder_button,self.excel_button,self.actual_button):
            b.pack(side="right",padx=(4,0))
            b.state(["disabled"])
        textframe=ttk.Frame(detail)
        textframe.pack(fill="both",expand=True)
        self.details=tk.Text(textframe,height=10,wrap="word",font=("TkFixedFont",10),state="disabled")
        ds=ttk.Scrollbar(textframe,orient="vertical",command=self.details.yview)
        self.details.configure(yscrollcommand=ds.set)
        self.details.pack(side="left",fill="both",expand=True)
        ds.pack(side="right",fill="y")
        self.status_text=tk.StringVar(value="Ready")
        footer=ttk.Frame(outer)
        footer.pack(fill="x",pady=(7,0))
        ttk.Label(footer,textvariable=self.status_text).pack(side="left")
        self.progress=ttk.Progressbar(footer,mode="indeterminate",length=120)
        self.progress.pack(side="right")

    def root_label(self):
        self.roots_text.set(f"{len(self.roots)} data folder(s)")

    def save_roots(self):
        try:
            config_write(self.config,self.roots)
        except OSError as exc:
            messagebox.showwarning("Could not save folders",str(exc),parent=self.window)
        self.root_label()

    def add_root(self):
        folder=filedialog.askdirectory(parent=self.window,title="Select experiment root folder",
                                      initialdir=self.roots[-1] if self.roots else None)
        if folder and path_key(folder) not in {path_key(p) for p in self.roots}:
            self.roots.append(folder)
            self.save_roots()
            self.refresh()

    def manage_roots(self):
        popup=tk.Toplevel(self.window)
        popup.title("Data folders")
        popup.geometry("720x300")
        popup.transient(self.window)
        popup.grab_set()
        listing=tk.Listbox(popup,selectmode="extended")
        listing.pack(fill="both",expand=True,padx=10,pady=10)
        for folder in self.roots:
            listing.insert("end",folder)
        buttons=ttk.Frame(popup)
        buttons.pack(fill="x",padx=10,pady=(0,10))
        def remove():
            for i in reversed(listing.curselection()):
                listing.delete(i)
        def done():
            self.roots=list(listing.get(0,"end"))
            popup.destroy()
            self.save_roots()
            self.refresh()
        ttk.Button(buttons,text="Remove selected",command=remove).pack(side="left")
        ttk.Button(buttons,text="Cancel",command=popup.destroy).pack(side="right")
        ttk.Button(buttons,text="Save",command=done).pack(side="right",padx=5)

    def refresh(self):
        if self.busy:
            return
        self.busy=True
        for button in (self.add_button,self.manage_button,self.refresh_button):
            button.state(["disabled"])
        self.progress.start(14)
        self.status_text.set("Scanning database folders…")
        roots=list(self.roots)
        def work():
            try:
                result=scan_roots(roots,self.home/"catalogue.sqlite3",
                                  lambda msg:self.messages.put(("progress",msg)))
                self.messages.put(("scan",result))
            except Exception as exc:
                self.messages.put(("scan_error",str(exc)))
        threading.Thread(target=work,daemon=True).start()

    def poll(self):
        while True:
            try:
                kind,payload=self.messages.get_nowait()
            except queue.Empty:
                break
            if kind=="progress":
                self.status_text.set(payload)
            elif kind in ("scan","scan_error"):
                self.busy=False
                self.progress.stop()
                for b in (self.add_button,self.manage_button,self.refresh_button):
                    b.state(["!disabled"])
                if kind=="scan":
                    self.items,self.errors,self.counts=payload
                    self.populate_filters()
                    self.apply_filters()
                else:
                    self.errors=[payload]
                    self.status_text.set("Scan failed; see Scan log.")
            elif kind=="actual":
                guid, rows, error=payload
                if self.selected and self.selected["guid"]==guid:
                    self.actual_button.state(["!disabled"])
                    if error:
                        messagebox.showerror("Could not read actual settings",error,parent=self.window)
                    else:
                        lines=["","RECORDED MEASUREMENT SETTINGS"]
                        for r in rows:
                            def ranges(a,b):
                                return "not recorded" if a is None else str(a) if a==b else f"{a} – {b}"
                            lines.append(f'{r["Channel"]}: {r["Readings"]} readings; {r["Cycles"] or 1} time point(s); '
                                         f'gain {ranges(r["GainMin"],r["GainMax"])}; '
                                         f'Z-position {ranges(r["ZMin"],r["ZMax"])} µm')
                        if not rows:
                            lines.append("No numeric measurement results found.")
                        self.set_details(detail_text(self.selected)+"\n"+"\n".join(lines))
        self.window.after(80,self.poll)

    def populate_filters(self):
        selected_channels={self.channels.get(i) for i in self.channels.curselection()}
        self.channels.delete(0,"end")
        for c in ordered(c for x in self.items for c in x["channels"]):
            self.channels.insert("end",c)
            if c in selected_channels:
                self.channels.selection_set("end")
        options={
            "user":ordered(x["user"] for x in self.items),
            "plate":[f"{p}-well" for p in sorted(set(p for x in self.items for p in x["formats"]))],
            "kind":ordered(k for x in self.items for k in x["kinds"]),
            "acquisition":ordered(x["acquisition"] for x in self.items),
            "status":ordered(x["status"] for x in self.items)
        }
        for key,vals in options.items():
            self.combos[key]["values"]=[ALL,*vals]
            if self.vars[key].get() not in vals:
                self.vars[key].set(ALL)

    def clear_filters(self):
        for key,var in self.vars.items():
            var.set("" if key in ("search","date_from","date_to") else
                    "All selected" if key=="channel_mode" else ALL)
        self.channels.selection_clear(0,"end")
        self.apply_filters()

    def schedule_filter(self):
        if self.filter_job:
            self.window.after_cancel(self.filter_job)
        self.filter_job=self.window.after(180,self.apply_filters)

    def values(self,item):
        return (item["date"][:16],item["name"],user_name(item["user"]),
                ", ".join(str(f) for f in item["formats"]),", ".join(item["channels"]),
                ", ".join(item["kinds"]),item["acquisition"],item["status"])

    def apply_filters(self):
        if self.filter_job:
            self.window.after_cancel(self.filter_job)
            self.filter_job=None
        if not hasattr(self,"counts"):
            self.counts=dict(files=0,read=0,cached=0)
        kwargs={k:v.get().strip() for k,v in self.vars.items()}
        for k in ("date_from","date_to"):
            if kwargs[k]:
                try:
                    if not re.fullmatch(r"\d{4}-\d{2}-\d{2}",kwargs[k]):
                        raise ValueError()
                    dt.date.fromisoformat(kwargs[k])
                except ValueError:
                    self.status_text.set("Enter dates in YYYY-MM-DD format (or leave blank).")
                    return
        if kwargs["date_from"] and kwargs["date_to"] and kwargs["date_from"]>kwargs["date_to"]:
            self.status_text.set("Start date must not be later than end date.")
            return
        kwargs["channels"]=[self.channels.get(i) for i in self.channels.curselection()]
        chosen=[i for i in self.items if matches(i,**kwargs)]
        column=[c[0] for c in self.columns].index(self.sort_column)
        chosen.sort(key=lambda i:tuple(i["formats"]) if self.sort_column=="formats"
                    else str(self.values(i)[column]).casefold(),reverse=self.descending)
        previous=self.selected["guid"] if self.selected else None
        self.tree.delete(*self.tree.get_children())
        self.visible={}
        selected_id=None
        for index,item in enumerate(chosen):
            iid=str(index)
            self.visible[iid]=item
            self.tree.insert("","end",iid=iid,values=self.values(item),tags=(item["status"],))
            if item["guid"]==previous:
                selected_id=iid
        if selected_id is not None:
            self.tree.selection_set(selected_id)
            self.tree.see(selected_id)
        self.selection_changed()
        self.status_text.set(f'{len(chosen):,} / {len(self.items):,} experiments  |  '
                             f'{self.counts["files"]:,} databases ({self.counts["cached"]:,} cached)  |  '
                             f'{len(self.errors):,} scan errors')

    def sort(self,key):
        self.descending=not self.descending if self.sort_column==key else False
        self.sort_column=key
        for name,title,_ in self.columns:
            self.tree.heading(name,text=title+(" ▼" if self.descending else " ▲") if name==key else title)
        self.apply_filters()

    def set_details(self,text):
        self.details.configure(state="normal")
        self.details.delete("1.0","end")
        self.details.insert("1.0",text)
        self.details.configure(state="disabled")

    def selection_changed(self,event=None):
        sel=self.tree.selection()
        self.selected=self.visible.get(sel[0]) if sel else None
        for b in (self.folder_button,self.excel_button,self.actual_button):
            b.state(["!disabled"] if self.selected else ["disabled"])
        self.set_details(detail_text(self.selected) if self.selected else "Select an experiment.")

    def show_errors(self):
        popup=tk.Toplevel(self.window)
        popup.title("Scan log")
        popup.geometry("850x350")
        txt=tk.Text(popup,wrap="word")
        scroll=ttk.Scrollbar(popup,command=txt.yview)
        txt.configure(yscrollcommand=scroll.set)
        scroll.pack(side="right",fill="y")
        txt.pack(fill="both",expand=True)
        txt.insert("1.0","\n\n".join(self.errors) if self.errors else "No scan errors.")
        txt.configure(state="disabled")

    def open(self,path):
        try:
            open_path(path)
        except OSError as exc:
            messagebox.showerror("Could not open",str(exc),parent=self.window)

    def open_folder(self):
        if self.selected:
            self.open(self.selected["folder"])

    def open_excel(self):
        if not self.selected:
            return
        try:
            files=excel_files(self.selected)
        except OSError as exc:
            messagebox.showerror("Could not locate exports",str(exc),parent=self.window)
            return
        if len(files)==1:
            self.open(files[0])
        elif not files:
            messagebox.showinfo("Excel export","No Excel export found in this experiment.",parent=self.window)
        else:
            popup=tk.Toplevel(self.window)
            popup.title("Choose Excel export")
            popup.geometry("800x300")
            listing=tk.Listbox(popup)
            listing.pack(fill="both",expand=True,padx=10,pady=10)
            for path in files:
                listing.insert("end",str(path.relative_to(self.selected["folder"])))
            listing.selection_set(0)
            def choose():
                sel=listing.curselection()
                if sel:
                    self.open(files[sel[0]])
                    popup.destroy()
            listing.bind("<Double-1>",lambda _:choose())
            ttk.Button(popup,text="Open selected",command=choose).pack(pady=(0,10))

    def read_actual(self):
        if not self.selected:
            return
        item=self.selected
        self.actual_button.state(["disabled"])
        def work():
            try:
                self.messages.put(("actual",(item["guid"],actual_settings(item),None)))
            except (OSError,sqlite3.Error) as exc:
                self.messages.put(("actual",(item["guid"],[],str(exc))))
        threading.Thread(target=work,daemon=True).start()


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("roots",nargs="*",help="Optional experiment root folder(s)")
    parser.add_argument("--scan-only",action="store_true",help="Index and print experiment metadata as JSON; no GUI")
    parser.add_argument("--data-home",type=Path,default=data_home(),help="Local directory for settings and catalogue")
    args=parser.parse_args()
    if args.scan_only:
        items,errors,counts=scan_roots(args.roots,args.data_home/"catalogue.sqlite3")
        print(json.dumps({"experiments":items,"errors":errors,"counts":counts},indent=2,ensure_ascii=True))
        return 1 if errors else 0
    window=tk.Tk()
    Browser(window,args.data_home,args.roots)
    window.mainloop()
    return 0


if __name__=="__main__":
    sys.exit(main())
