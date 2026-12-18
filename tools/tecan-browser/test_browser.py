"""Standard-library tests. All fixtures are synthetic, no instrument data."""
import contextlib
import hashlib
from pathlib import Path
import shutil
import sqlite3
import tempfile
import time
import tkinter as tk
import unittest

import tecan_browser as b


def fixture(path, *, kinetic=False):
    path.parent.mkdir(parents=True, exist_ok=True)
    with contextlib.closing(sqlite3.connect(path)) as con, con:
        con.executescript("""
        CREATE TABLE Workspace(Id, ObjectId, Name, CompletedAt);
        CREATE TABLE MethodSnapshot(Id, WorkspaceId, MethodName);
        CREATE TABLE Execution(Id, ObjectId, CreatedAt, CreatedByUser, MethodSnapshotId);
        CREATE TABLE Strip(Id, MethodSnapshotId, StripTypeId, StripIndex);
        CREATE TABLE StripType(Id, Name);
        CREATE TABLE DataLabel(Id, StripId, OutputName, LabelIndex);
        CREATE TABLE SampleHolderStrip(Id, StripId, PlateDefintionId, PlateIndex);
        CREATE TABLE PlateDefinition(Id, Name, Rows, Columns);
        CREATE TABLE SelectedWell(Id, SampleHolderStripId);
        CREATE TABLE ScopeType(Id, Name);
        CREATE TABLE StateType(Id, Name);
        CREATE TABLE ExecutionEvent(Id, ExecutionId, ScopeTypeId, StateTypeId, CreatedAt);
        CREATE TABLE StripSummary(Id, StripId, LabelName, SettingName, Value, Unit);
        CREATE TABLE MeasurementResult(Id, ResultContextId, DataLabelId, Gain, ZPosition);
        CREATE TABLE ResultContext(Id, ExecutionId, CycleIndex);
        INSERT INTO MethodSnapshot VALUES (1,1,'method');
        INSERT INTO StripType VALUES (1,'Plate'),(2,'FluorescenceIntensity'),(3,'KineticLoop'),(4,'DataAnalysis');
        INSERT INTO Strip VALUES (1,1,1,0),(2,1,2,1),(4,1,4,3);
        INSERT INTO DataLabel VALUES (1,2,'GFP',0),(3,4,'processed GFP',2);
        INSERT INTO SampleHolderStrip VALUES (1,1,1,0);
        INSERT INTO PlateDefinition VALUES (1,'Example plate',4,6);
        INSERT INTO SelectedWell VALUES (1,1),(2,1);
        INSERT INTO ScopeType VALUES (1,'Execution'),(2,'Operation');
        INSERT INTO StateType VALUES (1,'Finished'),(2,'Aborted');
        INSERT INTO StripSummary VALUES (1,2,'GFP','ExcitationWavelength','485','[nm]');
        INSERT INTO ResultContext VALUES (1,1,NULL);
        INSERT INTO MeasurementResult VALUES (1,1,1,124,30500);
        INSERT INTO ExecutionEvent VALUES (2,1,2,1,'2026-09-30 14:02:00');
        """)
        if kinetic:
            con.executescript("""
            INSERT INTO Strip VALUES (3,1,3,2),(5,1,2,4);
            INSERT INTO DataLabel VALUES (2,5,'mCherry',1);
            INSERT INTO ExecutionEvent VALUES (1,1,1,2,'2026-09-30 14:01:00');
            """)
        else:
            con.execute("INSERT INTO ExecutionEvent VALUES (1,1,1,1,'2026-09-30 14:01:00')")
        con.execute("INSERT INTO Workspace VALUES (1,?,?,?)",
                    ("k" if kinetic else "s","Loop" if kinetic else "Single","2026-09-30"))
        con.execute("INSERT INTO Execution VALUES (1,?,?,?,1)",
                    ("kinetic" if kinetic else "single","2026-09-29" if kinetic else "2026-09-17","PC\\operator"))


class BrowserTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root=Path(self.temp.name)/"Experiments"
        self.cache=Path(self.temp.name)/"index.sqlite3"
        self.s=self.root/"one"/"Database"/"a.db"
        self.k=self.root/"two"/"Database"/"b.db"
        fixture(self.s)
        fixture(self.k,kinetic=True)

    def test_metadata(self):
        single=b.inspect_database(self.s)[0]
        loop=b.inspect_database(self.k)[0]
        self.assertEqual(single["acquisition"],"Single time point")
        self.assertEqual(loop["acquisition"],"Kinetic")
        self.assertEqual(loop["status"],"Aborted")  # not the later Operation Finished
        self.assertEqual(single["channels"],["GFP"])
        self.assertEqual(loop["channels"],["GFP","mCherry"])
        self.assertEqual(single["formats"],[24])
        self.assertEqual(single["selected_wells"],2)
        self.assertIn("485",b.detail_text(single))
        self.assertEqual(b.actual_settings(single)[0]["GainMin"],124)

    def test_filters(self):
        s,k=b.inspect_database(self.s)[0],b.inspect_database(self.k)[0]
        self.assertTrue(b.matches(k,channels=["GFP","mCherry"],acquisition="Kinetic",plate="24-well"))
        self.assertFalse(b.matches(s,channels=["GFP","mCherry"]))
        self.assertTrue(b.matches(s,channels=["GFP","mCherry"],channel_mode="Any selected"))
        self.assertFalse(b.matches(k,channels=["GFP"],channel_mode="Exactly selected"))
        self.assertTrue(b.matches(s,channels=["GFP"],channel_mode="Exactly selected"))
        self.assertTrue(b.matches(k,date_from="2026-09-28",search="operator loop"))
        self.assertFalse(b.matches(s,date_from="2026-09-28"))
        self.assertFalse(b.matches(k,status="Finished"))
        self.assertTrue(b.matches(k,user="PC\\operator"))

    def test_scan_cache_readonly_and_duplicates(self):
        original=hashlib.sha256(self.s.read_bytes()).digest()
        items,errors,counts=b.scan_roots([self.root],self.cache)
        self.assertEqual((len(items),len(errors),counts["read"]),(2,0,2))
        items,errors,counts=b.scan_roots([self.root],self.cache)
        self.assertEqual(counts["cached"],2)
        self.assertEqual(counts["read"],0)
        self.assertEqual(hashlib.sha256(self.s.read_bytes()).digest(),original)
        third=self.root/"two"/"Database"/"copied.db"
        shutil.copy2(self.s,third)
        (third.parent/"corrupt.db").write_text("not a database")
        items,errors,counts=b.scan_roots([self.root],self.cache)
        self.assertEqual((len(items),len(errors),counts["files"]),(2,1,4))
        with contextlib.closing(sqlite3.connect(self.k)) as con, con:
            con.execute("UPDATE Workspace SET Name='Changed experiment'")
        items,errors,counts=b.scan_roots([self.root],self.cache)
        self.assertIn("Changed experiment",[x["name"] for x in items])

    def test_scan_directory_and_exports(self):
        wrong=self.root/"one"/"Export"/"other.db"
        wrong.parent.mkdir()
        shutil.copy2(self.s,wrong)
        export=wrong.parent/"report.xlsx"
        export.touch()
        self.assertEqual(set(b.discover(self.root)),{self.s,self.k})
        self.assertEqual(b.excel_files(b.inspect_database(self.s)[0]),[export])

    def test_gui_smoke(self):
        try:
            window = tk.Tk()
        except tk.TclError as exc:
            self.skipTest(f"No Tk display: {exc}")
        self.addCleanup(window.destroy)
        window.withdraw()
        app = b.Browser(window, Path(self.temp.name) / "app", [str(self.root)])
        deadline = time.monotonic() + 10
        while app.busy and time.monotonic() < deadline:
            window.update()
            time.sleep(0.02)
        self.assertFalse(app.busy)
        self.assertEqual(len(app.tree.get_children()), 2)
        app.vars["acquisition"].set("Kinetic")
        app.apply_filters()
        self.assertEqual(len(app.tree.get_children()), 1)
        app.tree.selection_set(app.tree.get_children()[0])
        app.selection_changed()
        self.assertIn("Aborted", app.details.get("1.0", "end"))

if __name__=="__main__":
    unittest.main()
