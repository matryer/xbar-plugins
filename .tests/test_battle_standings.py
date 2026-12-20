import runpy
import unittest
from datetime import datetime, timezone
from pathlib import Path

plugin = runpy.run_path(str(Path(__file__).resolve().parents[1] / "Games/battle-standings.5m.py"))
menu = plugin["standings_menu"]
watch = plugin["watchlist_menu"]
entries = [plugin["Entry"](i, f"Bot{i}", 100 - i, 1, 0, 0) for i in range(1, 9)]
now = datetime(2026, 1, 1, tzinfo=timezone.utc)


class WatchlistTest(unittest.TestCase):
    def test_order_case_and_duplicates(self):
        self.assertEqual(watch(entries, " bot8 , Bot1, BOT8,, absent "), [
            "Watchlist", "#8  Bot8  ·  92 pts | emojize=false",
            "#1  Bot1  ·  99 pts | emojize=false",
            "Not in feed · absent | emojize=false", "---",
        ])

    def test_title_and_existing_menu(self):
        for favorite in ("", "Bot6", "missing"):
            original = menu(now, entries, favorite)
            self.assertEqual(menu(now, entries, favorite, " , , "), original)
            changed = menu(now, entries, favorite, "Bot7")
            self.assertEqual(changed[0], original[0])
            self.assertEqual(changed[changed.index("Public ladder"):],
                             original[original.index("Public ladder"):])

    def test_empty_feed_and_menu_controls(self):
        lines = watch([], "x|foo=1\n---")
        self.assertEqual(len(lines), 3)
        self.assertEqual(lines[1], "Not in feed · x¦foo=1 --- | emojize=false")

    def test_bound(self):
        self.assertEqual(len(watch([], ",".join(map(str, range(100))))), 12)


if __name__ == "__main__":
    unittest.main()
