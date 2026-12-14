#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Edward Kmett
# SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
"""Check persistent local sessions across browser and terminal frontends.

Usage: python3 test/editor-session.py /absolute/path/to/hide [--help-search-only | --agents-privacy-only]
Requires a POSIX pseudo-terminal and an executable built with browser support.
Only sessions created for this test's temporary files are closed.
"""
from contextlib import contextmanager
import fcntl
import json
import os
import pathlib
import pty
import re
import runpy
import secrets
import select
import signal
import struct
import subprocess
import sys
import tempfile
import termios
import time

helpers = {}
exec(pathlib.Path(__file__).with_name('remote-browser.py').read_text().split('\nbinary=', 1)[0], helpers)
WebSocket, Display = helpers['WebSocket'], helpers['Display']
wire = runpy.run_path(str(pathlib.Path(__file__).with_name('remote-session.py')))
binary = str(pathlib.Path(sys.argv[1]).resolve())


def wait_for(predicate, seconds=15):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        result = predicate()
        if result:
            return result
        time.sleep(.05)
    raise AssertionError('Timed out waiting for session state')


def display_text(display):
    return '\n'.join(''.join(run if isinstance(run, str) else run[0]
                            for span in (row or []) for run in span[4])
                     for row in display.rows)


with tempfile.TemporaryDirectory(prefix='hide-session-') as directory:
    root = pathlib.Path(directory)
    source = root / 'unsaved λ.txt'
    second = root / 'second.txt'
    source.write_text('original\n')
    second.write_text('second\n')
    env = dict(os.environ, THC_EDIT_WEB_OPEN='0', TERM='xterm-256color',
               hide_datadir=str(pathlib.Path(__file__).resolve().parents[1]), XDG_DATA_HOME=str(root/'data'), XDG_CONFIG_HOME=str(root/'config'))
    processes, sockets, logs, sessions = [], [], [], set()
    catalog = root/'data/thc-edit/sessions'

    def discover():
        if catalog.exists():
            for path in catalog.glob('*.json'):
                try:
                    record = json.loads(path.read_text())
                    if any(str(file) in record.get('sessionArguments', []) for file in (source, second)):
                        sessions.add(record['sessionId'])
                except (OSError, ValueError):
                    pass

    def web(arguments, *, process_env=env, cwd=None):
        log = tempfile.TemporaryFile(mode='w+')
        logs.append(log)
        process = subprocess.Popen([binary, '--web', *arguments], env=process_env, cwd=cwd,
                                   stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=log)
        processes.append(process)
        def address():
            log.seek(0)
            text = log.read()
            found = re.search(r'Haskell browser: (http://\S+)', text)
            if found:
                return found.group(1)
            if process.poll() is not None:
                raise AssertionError(text)
        ws = WebSocket(wait_for(address))
        sockets.append(ws)
        display = Display(ws)
        display.until('frame')
        discover()
        return process, ws, display

    def event(ws, display, serial, **fields):
        ws.send(dict(seq=serial, **fields))
        display.until('ack', lambda value: value['seq'] == serial)

    def expect_text(display, expected):
        if expected not in display_text(display):
            display.until('frame', lambda _: expected in display_text(display))

    def detach(process, ws, sig):
        process.send_signal(sig)
        output = process.communicate(timeout=10)[0].decode()
        ws.close()
        found = re.search(r'^Session: ([a-f0-9]{48})$', output, re.MULTILINE)
        assert found, output
        assert 'Resume: hide --resume ' + found.group(1) in output, output
        sessions.add(found.group(1))
        return found.group(1)

    @contextmanager
    def editor_tools(ident, *, process_env=env):
        bridge = subprocess.Popen([binary, '--mcp-editor', ident], env=process_env,
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                  text=True, bufsize=1)
        def rpc(serial, method, params):
            bridge.stdin.write(json.dumps(dict(jsonrpc='2.0', id=serial, method=method, params=params)) + '\n')
            bridge.stdin.flush()
            assert select.select([bridge.stdout], [], [], 10)[0], 'MCP response timed out'
            reply = json.loads(bridge.stdout.readline())
            assert reply.get('id') == serial and 'error' not in reply, reply
            return reply['result']
        def tool(serial, name, arguments=None):
            reply = rpc(serial, 'tools/call', dict(name=name, arguments=arguments or {}))
            assert not reply.get('isError'), reply
            return json.loads(reply['content'][0]['text'])
        try:
            initialized = rpc(1, 'initialize', dict(protocolVersion='2025-11-25', capabilities={},
                                                   clientInfo=dict(name='session-test', version='1')))
            assert 'tools' in initialized['capabilities'], initialized
            bridge.stdin.write(json.dumps(dict(jsonrpc='2.0', method='notifications/initialized')) + '\n')
            bridge.stdin.flush()
            yield rpc, tool
        finally:
            bridge.stdin.close()
            try:
                bridge.wait(timeout=10)
            except subprocess.TimeoutExpired:
                bridge.terminate()
                bridge.wait(timeout=10)
            bridge.stdout.close()
            bridge.stderr.close()

    def inspect_live_editor(ws, display):
        discover()
        ident = next(ident for ident in sessions
                     if str(source) in json.loads((catalog / (ident + '.json')).read_text())['sessionArguments'])
        with editor_tools(ident) as (rpc, tool):
            names = {item['name'] for item in rpc(2, 'tools/list', {})['tools']}
            assert {'list_windows', 'list_buffers', 'read_buffer', 'read_selection'} <= names, names
            buffers = tool(3, 'list_buffers')['buffers']
            buffer = next(item for item in buffers if item['path'] and pathlib.Path(item['path']).resolve() == source.resolve())
            assert buffer['modified'], buffer
            arguments = dict(bufferId=buffer['bufferId'])
            assert tool(4, 'read_buffer', arguments)['text'] == 'persistent unsaved λ'
            assert tool(5, 'list_windows')['windows']
            # Introspection must leave the display's writer ownership intact.
            event(ws, display, 3, type='paste', text='+')
            assert tool(6, 'read_buffer', arguments)['text'] == 'persistent unsaved λ+'
            event(ws, display, 4, type='command', command='hide.edit.undo')
            assert tool(7, 'read_buffer', arguments)['text'] == 'persistent unsaved λ'

    def terminal(ident, *, choose=False, prefix=None, typed=b'!'):
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 25, 80, 0, 0))
        before = termios.tcgetattr(slave)
        arguments = [binary, '--terminal', '--resume']
        if not choose:
            arguments.append(prefix or ident)
        process = subprocess.Popen(arguments, env=env,
                                   stdin=slave, stdout=slave, stderr=slave)
        processes.append(process)
        output = bytearray()
        def painted():
            if select.select([master], [], [], .05)[0]:
                output.extend(os.read(master, 65536))
            if process.poll() is not None:
                raise AssertionError(bytes(output).decode(errors='replace'))
            return b'persistent unsaved' in output
        try:
            if choose:
                def offered():
                    if select.select([master], [], [], .05)[0]:
                        output.extend(os.read(master, 65536))
                    if process.poll() is not None:
                        raise AssertionError(bytes(output).decode(errors='replace'))
                    return b'Resume session number (empty to cancel):' in output
                wait_for(offered)
                selected = re.search(rb'(?:^|\n)([0-9]+)\) ' + ident.encode() + rb' ', output)
                assert selected, bytes(output)
                os.write(master, selected.group(1) + b'\n')
            wait_for(painted)
            # Detach immediately after typing: the frontend must flush input.
            os.write(master, typed + b'\x1d')
            def detached():
                if select.select([master], [], [], .05)[0]:
                    output.extend(os.read(master, 65536))
                return process.poll() is not None
            wait_for(detached, 10)
            while select.select([master], [], [], .05)[0]:
                output.extend(os.read(master, 65536))
            assert process.returncode == 0, bytes(output)
            assert ('Session: ' + ident).encode() in output, bytes(output)
            after = termios.tcgetattr(slave)
            # macOS sets a kernel-owned pending-retype flag on canonical restore.
            before[3] &= ~getattr(termios, 'PENDIN', 0)
            after[3] &= ~getattr(termios, 'PENDIN', 0)
            assert before == after, 'Terminal settings were not restored'
        finally:
            if process.poll() is None:
                process.terminate()
                process.wait(timeout=10)
            os.close(master)
            os.close(slave)

    def platform_keys(ws, display):
        serial = 100
        def send(**fields):
            nonlocal serial
            serial += 1
            event(ws, display, serial, **fields)
        send(type='frontend', mode=3, mac=True)
        send(type='command', command='hide.edit.select-all')
        serial += 1
        ws.send(dict(seq=serial, type='key', key='j', mods=['cmd','shift']))
        copied = display.until('copy')
        assert copied['text'] == 'persistent unsaved λ', copied
        display.until('ack', lambda value: value['seq'] == serial)
        # A removed paste accelerator must preserve the selected text.
        send(type='key', key='v', mods=['cmd'])
        expect_text(display, 'persistent unsaved λ')
        serial += 1
        ws.send(dict(seq=serial, type='key', key='k', mods=['cmd','shift']))
        display.until('paste-request')
        display.until('ack', lambda value: value['seq'] == serial)
        send(type='paste', text='clipboard replacement')
        expect_text(display, 'clipboard replacement')
        send(type='command', command='hide.edit.undo')
        expect_text(display, 'persistent unsaved λ')
        config = root/'thc.toml'
        config.write_text('[editor.keybindings.macos.source]\n"hide.edit.copy" = ["Cmd+Shift+J"]\n"hide.edit.paste" = ["Cmd+Shift+L"]\n"hide.source.copy-location" = ["Cmd+Alt+Shift+U"]\n[editor.keybindings.macos.dialog]\n"hide.search.replace" = ["Cmd+Shift+Y"]\n')
        send(type='menu', command='hide.bindings.reload')
        if ('Cmd+Shift+L','hide.edit.paste') not in map(tuple,display.meta.get('bindings', [])):
            display.until('frame', lambda value: ['Cmd+Shift+L','hide.edit.paste'] in value.get('bindings', []))
        serial += 1
        ws.send(dict(seq=serial, type='key', key='l', mods=['cmd','shift']))
        display.until('paste-request')
        display.until('ack', lambda value: value['seq'] == serial)
        send(type='frontend', mode=3, mac=False)
        send(type='frontend', mode=3, mac=True)
        send(type='command', command='hide.search.find')
        if ['Cmd+Shift+Y','hide.search.replace'] not in display.meta.get('bindings', []):
            display.until('frame', lambda value: ['Cmd+Shift+Y','hide.search.replace'] in value.get('bindings', []))
        assert ['Cmd+Shift+Y','hide.search.replace'] in display.meta.get('bindings', []), display.meta
        assert not any(name == 'hide.edit.copy' for _, name in display.meta.get('bindings', [])), display.meta
        send(type='key', key='f', mods=['cmd','alt'])
        assert 'Replace with' not in display_text(display), display_text(display)
        send(type='key', key='y', mods=['cmd','shift'])
        expect_text(display, 'Replace with')
        send(type='key', key='c', mods=['ctrl'])
        if ['Cmd+Shift+J','hide.edit.copy'] not in display.meta.get('bindings', []):
            display.until('frame', lambda value: ['Cmd+Shift+J','hide.edit.copy'] in value.get('bindings', []))
        expect_text(display, 'persistent unsaved λ')
        send(type='frontend', mode=3, mac=False)
        # The shared canvas popup paints effective keys in real protocol cells;
        # clicking the key span must retain the host's context clipboard route.
        send(type='frontend', mode=3, mac=True)
        send(type='mouse', action='down', x=30, y=4, button=2)
        def shortcut_hit():
            for y, (row, text) in enumerate(zip(display.rows, display.text_rows())):
                if 'Copy Location' not in text:
                    continue
                start, end, shortcut = None, None, ''
                for x, fg, _, _, chunks in row or []:
                    if fg != 0xaa0000:
                        start, end, shortcut = None, None, ''
                        continue
                    if x != end:
                        start, shortcut = x, ''
                    # Wide glyphs can occupy separate spans. Use their cell
                    # widths to identify one contiguous painted shortcut.
                    for chunk in chunks:
                        shortcut += chunk if isinstance(chunk, str) else chunk[0]
                    end = x + sum(len(chunk) if isinstance(chunk, str) else chunk[1]
                                  for chunk in chunks)
                    if shortcut == '⌥⇧⌘U':
                        return start + 2, y
        display.wait_frame(lambda: shortcut_hit() is not None and not display.meta.get('bindingsActive'))
        x, y = shortcut_hit()
        popup_row = display.text_rows()[y]
        serial += 1
        ws.send(dict(seq=serial, type='mouse', action='down', x=x, y=y, button=0))
        observed, acknowledged, location = [], False, None

        def click_state():
            return dict(point=(x, y), seq=serial, popup_row=popup_row, packets=observed,
                        current_screen=display_text(display))

        # Consume both consequences of the single click. Keep the acknowledgement
        # for diagnosis even when the host never emits the clipboard reply.
        try:
            for _ in range(200):
                packet = display.read()
                kind = packet.get('type')
                observed.append((kind, packet.get('seq')))
                if kind == 'copy':
                    location = packet
                if kind == 'ack' and packet['seq'] == serial:
                    acknowledged = True
                if acknowledged and location is not None:
                    break
        except (TimeoutError, EOFError) as exc:
            raise AssertionError(('Copy Location click did not complete', click_state())) from exc
        assert acknowledged and location is not None, click_state()
        assert pathlib.Path(location['text'].rsplit(':',2)[0]).resolve() == source.resolve(), location
        send(type='frontend', mode=3, mac=False)
        send(type='key', key='End')
        print('Live context Mac shortcut cells and shortcut-area clipboard click passed')
        print('Live dialog search remap, removed old chord and action-specific projection passed')
        print('Live macOS-profile clipboard remaps, removed accelerator, and worker reload across browser transport passed')

    def open_contributed_menu(display, send, mnemonic, title, name):
        def nodes():
            return (display.meta.get('semanticMenu') or {}).get('nodes', [])

        def current():
            return next((node['id'] for node in nodes() if node['current']), None)

        send(type='key', key=mnemonic, mods=['alt'])
        display.wait_frame(lambda: any(node['role'] == 'menu' and node['name'] == title for node in nodes()))
        item = next(node for node in nodes() if node['name'] == name)
        assert item['enabled'], name
        for _ in nodes():
            previous = current()
            if previous == item['id']:
                break
            send(type='key', key='ArrowDown')
            display.wait_frame(lambda: current() != previous)
        assert current() == item['id'], name
        send(type='key', key='Enter')

    def help_search(streamer=False):
        original = source.read_bytes()
        before = sessions.copy()
        process, ws, display = web(['--streamer' if streamer else '--no-streamer', str(source)])
        created = sessions - before
        assert len(created) == 1, created
        serial = 0
        if streamer:
            private_query = 'hide-private-search-' + secrets.token_hex(12)
            read_packet = display.read

            def read_without_private_query():
                packet = read_packet()
                assert private_query not in json.dumps(packet), 'Private query in browser packet'
                assert private_query not in display_text(display), 'Private query in painted browser cells'
                dialog = packet.get('semanticDialog') or {}
                if dialog.get('present'):
                    assert dialog['nodes'] == [], 'Private dialog nodes in Streamer mode'
                return packet

            display.read = read_without_private_query

        def send(**fields):
            nonlocal serial
            serial += 1
            event(ws, display, serial, **fields)

        def excerpt():
            return display.meta.get('semanticSource') or {}

        def selection():
            return (excerpt().get('help') or {}).get('selectedLink')

        def modal():
            return display.meta.get('semanticDialog') or {}

        def focused_control():
            return next((node['name'] for node in modal().get('nodes', []) if node['focused']), None)

        send(type='frontend', mode=3, mac=False)
        send(type='key', key='F1')
        display.wait_frame(lambda: 'Editor guide' in excerpt().get('value', ''))
        send(type='key', key='Tab')
        display.wait_frame(lambda: selection() == 'Install hide')
        contents_selection = selection()

        open_contributed_menu(display, send, 'h', 'Help', 'Search documentation…')
        if streamer:
            display.wait_frame(lambda: modal().get('present') is True)
            assert modal()['nodes'] == [] and not excerpt().get('present')
            send(type='text-input', text=private_query)
            send(type='key', key='Enter')
            display.wait_frame(lambda: modal().get('present') is False and
                               ('hide.help.back', True) in map(tuple, display.meta.get('menuState', [])))
            assert modal()['nodes'] == [] and not excerpt().get('present')
        else:
            display.wait_frame(lambda: focused_control() == 'Search text')
            assert [(node['role'], node['name']) for node in modal()['nodes']] == [
                ('dialog', 'Search documentation'), ('textbox', 'Search text'),
                ('button', 'Search'), ('button', 'Cancel')]
            assert not excerpt().get('present')
            send(type='key', key='Tab')
            display.wait_frame(lambda: focused_control() == 'Search')
            send(type='key', key='Tab', mods=['shift'])
            display.wait_frame(lambda: focused_control() == 'Search text')
            query = 'a project compiler or an agent provider'
            send(type='text-input', text=query)
            display.wait_frame(lambda: any(node['role'] == 'textbox' and node['focused'] and node['value'] == query
                                           for node in modal().get('nodes', [])))
            send(type='key', key='Enter')
            display.wait_frame(lambda: 'Documentation search' in excerpt().get('value', '') and
                               re.search(r'editing\.md:\d+', excerpt().get('value', '')))
            assert modal()['present'] is False and modal()['nodes'] == []
            send(type='key', key='Tab')
            display.wait_frame(lambda: re.fullmatch(r'editing\.md:\d+', selection() or ''))
            result_selection = selection()

            send(type='key', key='Enter')
            display.wait_frame(lambda: query in ' '.join(' '.join(
                excerpt().get('value', '').splitlines()[:3]).split()) and
                'Documentation search' not in excerpt().get('value', ''))
            send(type='key', key='ArrowLeft', mods=['alt'])
            display.wait_frame(lambda: selection() == result_selection)
        send(type='key', key='ArrowLeft', mods=['alt'])
        display.wait_frame(lambda: selection() == contents_selection and
                           'Editor guide' in excerpt().get('value', ''))
        assert not display.meta['dirty'] and source.read_bytes() == original

        send(type='command', command='hide.app.quit')
        display.until('closed')
        assert process.wait(timeout=10) == 0
        wait_for(lambda: all(not (catalog / (ident + '.json')).exists() for ident in created))
        sessions.difference_update(created)
        assert source.read_bytes() == original
        if streamer:
            print('Live browser Streamer mode hides private Help search dialog and results, then restores public Help')
        else:
            print('Live browser Help search exposes dialog focus, opens the guide, and restores selections with Back')

    def agents_privacy(streamer=False):
        home = root / 'agents-fixture'
        config = home / 'config' / 'thc-edit'
        config.mkdir(parents=True, exist_ok=True)
        settings = config / 'agents.json'
        profile = 'fixture-' + secrets.token_hex(4)
        argument = 'argument-' + secrets.token_hex(6)
        environment = 'environment-' + secrets.token_hex(6)
        executable = str(home / 'no-provider-executable')
        settings.write_text(json.dumps(dict(selected=profile, launches={profile: dict(
            executable=executable, arguments=[argument], environment={'FIXTURE_SETTING': environment})})))
        settings.chmod(0o600)
        saved_settings = settings.read_bytes()
        runtime = home / 'runtime'
        runtime.mkdir(mode=0o700, exist_ok=True)
        process_env = dict(env, HOME=str(home), XDG_CONFIG_HOME=str(home / 'config'),
                           XDG_CACHE_HOME=str(home / 'cache'), XDG_STATE_HOME=str(home / 'state'),
                           XDG_RUNTIME_DIR=str(runtime))
        before = sessions.copy()
        process, ws, display = web(['--streamer' if streamer else '--no-streamer', str(source)],
                                   process_env=process_env, cwd=home)
        ident, = sessions - before
        serial = 0
        private = (profile, argument, environment, 'FIXTURE_SETTING', 'no-provider-executable')
        if streamer:
            read_packet = display.read

            def read_without_config():
                packet = read_packet()
                dialog = packet.get('semanticDialog') or {}
                if dialog.get('present'):
                    assert dialog['nodes'] == [], 'Private Agents dialog in Streamer mode'
                safe_text = json.dumps(packet) + display_text(display)
                assert not any(token in safe_text for token in private), 'Streamer packet contained launch settings'
                return packet

            display.read = read_without_config

        def send(**fields):
            nonlocal serial
            serial += 1
            event(ws, display, serial, **fields)

        def modal():
            return display.meta.get('semanticDialog') or {}

        def nodes():
            return modal().get('nodes', [])

        def selected_option():
            return next((node['name'] for node in nodes() if node['role'] == 'option' and node['selected']), None)

        def open_agents():
            open_contributed_menu(display, send, 'o', 'Options', 'Agents…')
            display.wait_frame(lambda: modal().get('present') is True)

        def choose(label):
            for _ in nodes():
                previous = selected_option()
                if previous == label:
                    break
                send(type='key', key='ArrowUp')
                display.wait_frame(lambda: selected_option() != previous)
            assert selected_option() == label, 'Could not select the named launch action'
            send(type='key', key='Enter')

        def close_dialog():
            send(type='key', key='Escape')
            display.wait_frame(lambda: modal().get('present') is False and not nodes())

        send(type='frontend', mode=3, mac=False)
        open_agents()
        if streamer:
            assert nodes() == [] and not (display.meta.get('semanticSource') or {}).get('present')
            close_dialog()
        else:
            assert nodes()[0]['name'] == 'Agents'
            assert any(node['role'] == 'listbox' and node['focused'] and profile in node['name']
                       for node in nodes()), 'Owner did not receive the chooser caption'
            assert selected_option() == 'Use ' + profile
            choose('Add launch…')
            display.wait_frame(lambda: any(node['role'] == 'dialog' and node['name'] == 'Add agent launch'
                                           for node in nodes()))
            fields = {node['name']: node['value'] for node in nodes() if node['role'] == 'textbox'}
            assert fields == {'Name': '', 'Executable': '', 'Arguments (JSON array)': '[]',
                              'Environment (JSON object)': '{}'}, 'Add inherited saved launch settings'
            close_dialog()
            open_agents()
            choose('Edit current launch…')
            display.wait_frame(lambda: any(node['role'] == 'dialog' and node['name'] == 'Agent launch'
                                           for node in nodes()))
            fields = {node['name']: node['value'] for node in nodes() if node['role'] == 'textbox'}
            assert argument in fields['Arguments (JSON array)'] and environment in fields['Environment (JSON object)']
            with editor_tools(ident, process_env=process_env) as (_, tool):
                guest = tool(2, 'editor_screen')
            assert guest['semanticDialog']['present'] and guest['semanticDialog']['nodes'] == []
            assert all(token not in json.dumps(guest) for token in private), 'Guest capture contained launch settings'
            close_dialog()
        assert settings.read_bytes() == saved_settings and not pathlib.Path(executable).exists()
        send(type='command', command='hide.app.quit')
        display.until('closed')
        assert process.wait(timeout=10) == 0
        wait_for(lambda: not (catalog / (ident + '.json')).exists())
        sessions.remove(ident)
        print('Live browser Agents privacy passed in ' + ('Streamer mode' if streamer else 'owner and guest views'))

    def wordstar_keys():
        target=root/'WordStar.hs'
        target.write_text('wordstar original\n')
        (root/'thc.toml').write_text('[editor.keybindings.graphical.wordstar]\n"hide.file.save" = ["Ctrl+Shift+J"]\n')
        process,ws,display=web(['--wordstar',str(target)])
        expect_text(display, 'wordstar original')
        assert ['Ctrl+Shift+J','hide.file.save'] in display.meta.get('bindings', []),display.meta
        event(ws,display,1,type='command',command='hide.edit.select-all')
        event(ws,display,2,type='paste',text='wordstar edit')
        expect_text(display,'wordstar edit')
        event(ws,display,3,type='key',key='F2',mods=[])
        assert target.read_text()=='wordstar original\n',target.read_text()
        event(ws,display,4,type='key',key='j',mods=['ctrl','shift'])
        wait_for(lambda:target.read_text()=='wordstar edit')
        event(ws,display,5,type='command',command='hide.app.quit')
        display.until('closed')
        process.wait(timeout=10)
        print('Live WordStar named Save remap and removed F2 accelerator passed')

    try:
        if sys.argv[2:] == ['--agents-privacy-only']:
            agents_privacy()
            agents_privacy(streamer=True)
            sys.exit(0)
        help_search()
        help_search(streamer=True)
        if sys.argv[2:] == ['--help-search-only']:
            sys.exit(0)
        agents_privacy()
        agents_privacy(streamer=True)
        wordstar_keys()
        (root/'thc.toml').write_text('[editor.keybindings.macos.source]\n"hide.edit.copy" = ["Cmd+Shift+J"]\n"hide.edit.paste" = ["Cmd+Shift+K"]\n"hide.source.copy-location" = ["Cmd+Alt+Shift+U"]\n[editor.keybindings.macos.dialog]\n"hide.search.replace" = ["Cmd+Shift+Y"]\n')
        process, ws, display = web([str(source)])
        expect_text(display, 'original')
        event(ws, display, 1, type='command', command='hide.edit.select-all')
        event(ws, display, 2, type='paste', text='persistent unsaved λ')
        expect_text(display, 'persistent unsaved λ')
        assert source.read_text() == 'original\n', 'Unsaved edit reached disk'
        platform_keys(ws, display)
        inspect_live_editor(ws, display)
        first_id = detach(process, ws, signal.SIGINT)
        assert (catalog / (first_id + '.json')).exists()

        process, ws, display = web([str(second)])
        second_id = detach(process, ws, signal.SIGTERM)
        assert first_id != second_id
        chooser = subprocess.run([binary, '--resume'], env=env, stdin=subprocess.DEVNULL,
                                 capture_output=True, text=True, timeout=10)
        listing = chooser.stdout + chooser.stderr
        assert first_id in listing and second_id in listing, listing
        assert 'Choose one with --resume ID.' in listing, listing

        terminal(first_id, choose=True)
        listed_ids = set(re.findall(r'[a-f0-9]{48}', listing))
        prefix = next(first_id[:length] for length in range(1, 48)
                      if sum(ident.startswith(first_id[:length]) for ident in listed_ids) == 1)
        terminal(first_id, prefix=prefix, typed=b'')
        assert source.read_text() == 'original\n', 'Terminal detached by saving unexpectedly'
        process, ws, display = web(['--resume=' + first_id])
        expect_text(display, 'persistent unsaved λ!')
        # The browser shortcut uses a frontend-only control, after queued input.
        ws.send(dict(type='paste', text='+', seq=1))
        ws.send(dict(type='detach'))
        display.until('detached')
        output = process.communicate(timeout=10)[0].decode()
        assert process.returncode == 0 and 'Session: ' + first_id in output, output
        assert (catalog / (first_id + '.json')).exists()
        ws.close()
        process, ws, display = web(['--resume=' + first_id])
        expect_text(display, 'persistent unsaved λ!+')
        event(ws, display, 1, type='command', command='hide.edit.undo')
        if 'persistent unsaved λ!+' in display_text(display):
            display.until('frame', lambda _: 'persistent unsaved λ!+' not in display_text(display))
        expect_text(display, 'persistent unsaved λ!')
        event(ws, display, 2, type='command', command='hide.edit.undo')
        if 'persistent unsaved λ!' in display_text(display):
            display.until('frame', lambda _: 'persistent unsaved λ!' not in display_text(display))
        expect_text(display, 'persistent unsaved λ')
        event(ws, display, 3, type='command', command='hide.edit.redo')
        expect_text(display, 'persistent unsaved λ!')
        event(ws, display, 4, type='key', key='F2')
        assert source.read_text() == 'persistent unsaved λ!'
        event(ws, display, 5, type='command', command='hide.app.quit')
        display.until('closed')
        process.wait(timeout=10)
        wait_for(lambda: not (catalog / (first_id + '.json')).exists())
        sessions.discard(first_id)
        ended = subprocess.run([binary, '--terminal', '--resume=' + first_id], env=env,
                               stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=10)
        assert ended.returncode != 0 and 'No unfinished session matches' in ended.stderr, ended
        assert not (catalog / (first_id + '.json')).exists(), 'Ended session was restarted'
        print('Local browser→terminal→browser sessions preserve unsaved edits and undo; SIGINT/SIGTERM and browser shortcut detach, interactive/nonTTY chooser, unique prefix and explicit resume, save/Exit cleanup and live read-only MCP passed')
    finally:
        for ws in sockets:
            ws.close()
        for process in processes:
            if process.poll() is None:
                process.terminate()
                process.wait(timeout=10)
        discover()
        for ident in sessions:
            relay = subprocess.Popen([binary, '--remote'], env=env, stdin=subprocess.PIPE,
                                     stdout=subprocess.PIPE, stderr=subprocess.PIPE, bufsize=0)
            try:
                wire['send'](relay, dict(type='hello', version=1, session=ident,
                                        client=secrets.token_hex(24), ack=0, resume=True, args=[]))
                wire['control'](relay, 'hello')
                wire['send'](relay, dict(type='key', key='Escape', seq=1))
                wire['control'](relay, 'ack')
                wire['send'](relay, dict(type='menu', command='hide.file.save', seq=2))
                wire['control'](relay, 'ack')
                wire['send'](relay, dict(type='command', command='hide.app.quit', seq=3))
                wire['control'](relay, 'closed')
            finally:
                relay.stdin.close()
                try:
                    relay.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    relay.terminate()
                    relay.wait(timeout=10)
                relay.stdout.close()
                relay.stderr.close()
        for log in logs:
            log.close()
