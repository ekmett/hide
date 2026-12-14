#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Edward Kmett
# SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
"""Inspect the installed Haskell editor, separately from the C provider fixture."""
import os
from pathlib import Path
import secrets
import subprocess
import sys
import tempfile
import time
import gi

gi.require_version("Atspi", "2.0")
from gi.repository import Atspi, GLib


def await_value(label, predicate, diagnostics=None):
    deadline = time.monotonic() + 20
    while time.monotonic() < deadline:
        value = predicate()
        if value:
            return value
        time.sleep(.02)
    raise AssertionError(f"{label}: {diagnostics()}" if diagnostics else label)


def roots():
    desktop = Atspi.get_desktop(0)
    for i in range(desktop.get_child_count()):
        app = desktop.get_child_at_index(i)
        for j in range(app.get_child_count()):
            node = app.get_child_at_index(j)
            if node.get_name() == "Hide":
                yield node


def children(node):
    return [node.get_child_at_index(i) for i in range(node.get_child_count())]


def defunct(node):
    return node.get_state_set().contains(Atspi.StateType.DEFUNCT)


def help_excerpt(root):
    return next((node for node in children(root) if node.get_role() == Atspi.Role.LABEL
                 and "Editor guide" in (node.get_name() or "")), None)


def help_diagnostics(root, retained=None):
    def describe(node):
        try:
            return (node.get_role_name(), (node.get_name() or "")[:160],
                    (node.get_description() or "")[:160], defunct(node))
        except GLib.Error as error:
            return str(error)[:160]

    try:
        observed = [describe(root.get_child_at_index(i))
                    for i in range(min(root.get_child_count(), 8))]
    except GLib.Error as error:
        observed = str(error)[:160]
    previous = describe(retained) if retained is not None else None
    return f"children={observed!r}, retained={previous!r}"


executable = str(Path(sys.argv[1]).resolve())
with tempfile.TemporaryDirectory(prefix="hide-atspi-editor-") as directory:
    work = Path(directory)
    env = dict(os.environ, HOME=directory, XDG_DATA_HOME=str(work / "data"))
    env.pop("THC_EDIT_SESSION", None)
    env.pop("THC_EDIT_CAPTURE_EXIT", None)
    if "HIDE_ATSPI_VULKAN_ICD_DIR" in env:
        candidates = list(Path(env["HIDE_ATSPI_VULKAN_ICD_DIR"]).glob("*lvp*.json"))
        assert len(candidates) == 1, "one software Vulkan ICD is required"
        env["VK_DRIVER_FILES"] = env["VK_ICD_FILENAMES"] = str(candidates[0])
    capture = work / "first-frame.bmp"
    env["THC_EDIT_CAPTURE"] = str(capture)
    session = secrets.token_hex(24)
    owned = []
    with (work / "editor.log").open("w+") as log:
        try:
            daemon = subprocess.Popen([executable, "--remote-daemon", session],
                                      cwd=directory, env=env, stdout=log, stderr=log)
            owned.append(daemon)
            record = work / "data" / "thc-edit" / "sessions" / (session + ".json")
            await_value("owned daemon did not publish its session", record.exists)
            frontend = subprocess.Popen([executable, "--resume", session, "--window", "--scale", "1"],
                                        cwd=directory, env=env, stdout=log, stderr=log)
            owned.append(frontend)
            root = await_value("installed editor window missing from AT-SPI", lambda: next(roots(), None))
            # The existing renderer capture is an actual completed-frame
            # receipt; do not assume an initial scene survives attach/resize.
            await_value("installed editor did not render its initial frame", lambda:
                        capture.exists() and capture.stat().st_size > 54)
            window = subprocess.check_output(["xdotool", "search", "--onlyvisible", "--pid", str(frontend.pid)],
                                             text=True, timeout=5).splitlines()[0]
            # This display belongs to the fixture. Focus the real SDL window so
            # xdotool sends XTEST keyboard input instead of targeted XSendEvent
            # messages, which take a different path through the X11 backend.
            subprocess.run(["xdotool", "windowfocus", "--sync", window], check=True, timeout=5)

            def key(value):
                subprocess.run(["xdotool", "key", value], check=True, timeout=5)

            def title():
                return subprocess.check_output(["xdotool", "getwindowname", window], text=True, timeout=5).strip()

            key("F10")
            menu = await_value("actual Haskell File menu missing", lambda: next(
                (node for node in children(root) if node.get_name() == "File"), None))
            assert menu.get_role() == Atspi.Role.MENU
            assert any("Open" in row.get_name() for row in children(menu))
            selected = [row for row in children(menu) if row.get_state_set().contains(Atspi.StateType.SELECTED)]
            assert len(selected) == 1 and selected[0].get_name() == "New"
            for row in children(menu):
                action = row.get_action_iface()
                assert action is None or action.get_n_actions() == 0
            key("Escape")
            await_value("Haskell menu close not published", lambda: root.get_child_count() == 0)
            await_value("Haskell menu retained reference survived close", lambda:
                        menu.get_state_set().contains(Atspi.StateType.DEFUNCT))
            key("F10")
            await_value("Haskell menu reopen not published", lambda: root.get_child_count() > 0)
            assert menu.get_state_set().contains(Atspi.StateType.DEFUNCT)
            key("Escape")
            await_value("Haskell menu did not close before opening Help", lambda: root.get_child_count() == 0)

            assert "hide Help" not in title(), "Help unexpectedly open before selecting Contents"
            key("F10")
            await_value("Haskell File menu did not open for Help navigation", lambda: next(
                (node for node in children(root) if node.get_role() == Atspi.Role.MENU
                 and node.get_name() == "File"), None), lambda: help_diagnostics(root))
            key("Left")
            help_menu = await_value("Left from File did not select the Help menu", lambda: next(
                (node for node in children(root) if node.get_role() == Atspi.Role.MENU
                 and node.get_name() == "Help"), None), lambda: help_diagnostics(root))
            selected_help = [row.get_name() for row in children(help_menu)
                             if row.get_state_set().contains(Atspi.StateType.SELECTED)]
            assert selected_help == ["Contents"], (selected_help, help_diagnostics(root, help_menu))
            key("Return")
            await_value("Help Contents did not open in the installed editor", lambda: "hide Help" in title(),
                        lambda: f"window title={title()[:160]!r}, {help_diagnostics(root)}")
            excerpt = await_value("installed editor Help excerpt missing", lambda: help_excerpt(root),
                                  lambda: f"window title={title()[:160]!r}, {help_diagnostics(root)}")
            assert "Install hide" in excerpt.get_name(), help_diagnostics(root, excerpt)
            assert not excerpt.get_state_set().contains(Atspi.StateType.EDITABLE), help_diagnostics(root, excerpt)
            action = excerpt.get_action_iface()
            assert action is None or action.get_n_actions() == 0, help_diagnostics(root, excerpt)

            second_link = "Selected link: Open, edit and save your first file"
            key("Tab")
            await_value("first Tab did not update the retained Help excerpt", lambda:
                        "Selected link: Install hide" in (excerpt.get_description() or "") and not defunct(excerpt),
                        lambda: help_diagnostics(root, excerpt))
            key("Tab")
            await_value("second Tab did not update the same Help excerpt", lambda:
                        second_link in (excerpt.get_description() or "") and not defunct(excerpt),
                        lambda: help_diagnostics(root, excerpt))

            key("F10")
            overlay = await_value("painted menu did not cover Help", lambda: next(
                (node for node in children(root) if node.get_role() == Atspi.Role.MENU), None),
                lambda: help_diagnostics(root, excerpt))
            await_value("painted menu did not retire the Help excerpt", lambda:
                        help_excerpt(root) is None and defunct(excerpt),
                        lambda: help_diagnostics(root, excerpt))
            key("Escape")

            def restored_help():
                node = help_excerpt(root)
                if node is not None and second_link in (node.get_description() or "") and defunct(overlay):
                    return node

            restored = await_value("closing the menu did not restore the selected Help link", restored_help,
                                   lambda: help_diagnostics(root, excerpt))
            assert defunct(excerpt) and not defunct(restored), help_diagnostics(root, excerpt)
            # Quit destroys the window on key press, before xdotool could send
            # its releases. This display belongs to the test and is retired below.
            subprocess.run(["xdotool", "keydown", "--window", window, "alt+x"], check=True, timeout=5)
            assert frontend.wait(timeout=8) == 0
            assert daemon.wait(timeout=8) == 0
            print("Installed Haskell editor menu and Help discovery, live link selection and retirement passed")
        except BaseException:
            log.flush()
            log.seek(0)
            print(log.read()[-8192:], file=sys.stderr)
            raise
        finally:
            for process in reversed(owned):
                if process.poll() is None:
                    process.terminate()
                    try:
                        process.wait(timeout=5)
                    except subprocess.TimeoutExpired:
                        process.kill()
                        process.wait(timeout=5)
