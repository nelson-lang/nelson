//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect, beforeEach, vi } from 'vitest';
import { MockEngine } from '../../src/rpc/mockEngine';
//=============================================================================
type Push = { channel: string; payload: unknown };
function makeEngine() {
  const pushes: Push[] = [];
  const engine = new MockEngine((channel, payload) => pushes.push({ channel, payload }));
  return { engine, pushes };
}
//=============================================================================
describe('MockEngine', () => {
  let engine: MockEngine;
  let pushes: Push[];
  beforeEach(() => {
    ({ engine, pushes } = makeEngine());
  });

  it('responds to ping', async () => {
    const r = (await engine.handle('ping', {})) as { pong: boolean; backend: string };
    expect(r.pong).toBe(true);
    expect(r.backend).toBe('mock');
  });

  it('evaluates a scalar into ans and echoes output', async () => {
    await engine.handle('term.input', { line: '42' });
    const out = pushes
      .filter((p) => p.channel === 'term.output')
      .map((p) => (p.payload as { text: string }).text)
      .join('');
    expect(out).toContain('42');
    expect(pushes.some((p) => p.channel === 'term.prompt')).toBe(true);
  });

  it('lists the seeded workspace variable A', async () => {
    const r = (await engine.handle('workspace.list', {})) as {
      variables: { name: string; className: string }[];
    };
    const a = r.variables.find((v) => v.name === 'A');
    expect(a).toBeTruthy();
    expect(a!.className).toBe('double');
  });

  it('offers completions for a prefix', async () => {
    const r = (await engine.handle('completion.request', { line: 'plo' })) as {
      prefix: string;
      builtin?: string[];
      macros?: string[];
    };
    const all = [...(r.builtin ?? []), ...(r.macros ?? [])];
    expect(all).toContain('plot');
  });

  it('controls profiler state through the dedicated RPC', async () => {
    const started = (await engine.handle('profile.control', { action: 'on' })) as {
      on: boolean;
    };
    expect(started.on).toBe(true);

    const stopped = (await engine.handle('profile.control', { action: 'off' })) as {
      on: boolean;
    };
    expect(stopped.on).toBe(false);
  });

  it('validates and changes the current directory with a native separator', async () => {
    const changed = (await engine.handle('fs.chdir', { path: '/workspace/examples' })) as {
      cwd: string;
      separator: string;
      recentDirectories: string[];
    };
    expect(changed).toEqual({
      cwd: '/workspace/examples',
      separator: '/',
      recentDirectories: ['/workspace/examples'],
    });
    const windows = (await engine.handle('fs.chdir', { path: 'C:\\workspace\\examples' })) as {
      cwd: string;
      separator: string;
      recentDirectories: string[];
    };
    expect(windows).toEqual({
      cwd: 'C:\\workspace\\examples',
      separator: '\\',
      recentDirectories: ['C:\\workspace\\examples', '/workspace/examples'],
    });
    await expect(engine.handle('fs.chdir', { path: 'relative/path' })).rejects.toThrow(
      'directory does not exist'
    );
  });

  it('tracks command-window directory changes in MRU order', async () => {
    await engine.handle('term.input', { line: "cd('/workspace/first')" });
    await engine.handle('term.input', { line: "cd('/workspace/second')" });
    await engine.handle('term.input', { line: "cd('/workspace/first')" });
    const current = (await engine.handle('fs.cwd', {})) as {
      cwd: string;
      recentDirectories: string[];
    };
    expect(current.cwd).toBe('/workspace/first');
    expect(current.recentDirectories).toEqual(['/workspace/first', '/workspace/second']);
  });

  it('provides backward-compatible dialog directory RPCs', async () => {
    await engine.handle('fs.chdir', { path: '/workspace/dialogs' });
    await expect(engine.handle('fs.dialog.start', { historyKey: 'desktop.open' })).resolves.toEqual(
      { directory: '/workspace/dialogs' }
    );
    await expect(
      engine.handle('fs.dialog.accept', {
        historyKey: 'desktop.open',
        mode: 'open',
        path: '/workspace/dialogs/example.m',
      })
    ).resolves.toEqual({ ok: true });
    await engine.handle('fs.chdir', { path: '/workspace/other' });
    await expect(
      engine.handle('fs.dialog.start', { historyKey: 'desktop.open', defaultPath: '.' })
    ).resolves.toEqual({ directory: '/workspace/dialogs' });
    await expect(
      engine.handle('fs.dialog.start', { historyKey: 'desktop.save', defaultPath: '.' })
    ).resolves.toEqual({ directory: '/workspace/other' });
  });

  it('reports that system file dialogs are unavailable in the browser mock', async () => {
    await expect(engine.handle('fs.dialog.native', { mode: 'open' })).resolves.toEqual({
      available: false,
      reason: 'not_webview',
    });
  });

  it('exports profiler data only when profiling is stopped', async () => {
    await engine.handle('profile.control', { action: 'on' });
    await expect(engine.handle('profile.export', {})).rejects.toThrow('profiler is running');

    await engine.handle('profile.control', { action: 'off' });
    const exported = (await engine.handle('profile.export', {})) as { index: string; url: string };
    expect(exported.index).toContain('profile_result/index.html');
    expect(exported.url).toContain('file://');
  });

  it('surf creates a figure flagged as a rotatable 3D axes with a View', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    expect(list.figures.length).toBeGreaterThan(0);
    const handle = list.figures[list.figures.length - 1].handle;
    const dl = (await engine.handle('figure.getDisplayList', { handle })) as {
      is3d?: boolean;
      view?: [number, number];
      primitives: unknown[];
      rotatableAxes?: { handle: number; rect: number[]; view: number[] }[];
    };
    expect(dl.is3d).toBe(true);
    expect(dl.view).toHaveLength(2);
    expect(dl.primitives.length).toBeGreaterThan(0);
    // A per-axes entry lets the client rotate the subplot under the cursor.
    expect(dl.rotatableAxes).toHaveLength(1);
    expect(dl.rotatableAxes?.[0].rect).toEqual([0, 0, 1, 1]);
    expect(dl.rotatableAxes?.[0].handle).toBeGreaterThan(0);
  });

  it('reports the desktop role (no standalone figure window in the mock)', async () => {
    await expect(engine.handle('client.role', {})).resolves.toEqual({
      role: 'desktop',
      launchMode: 'none',
    });
  });

  it('figure.list and figure.created report a windowStyle', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as {
      figures: { handle: number; windowStyle?: string }[];
    };
    expect(list.figures.length).toBeGreaterThan(0);
    expect(list.figures[list.figures.length - 1].windowStyle).toBe('normal');
    const created = pushes.find((p) => p.channel === 'figure.created');
    expect((created?.payload as { windowStyle?: string }).windowStyle).toBe('normal');
  });

  it('figure.close destroys the figure so a later surf creates one again', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const before = (await engine.handle('figure.list', {})) as {
      figures: { handle: number }[];
    };
    const handle = before.figures[before.figures.length - 1].handle;

    await expect(engine.handle('figure.close', { handle })).resolves.toEqual({ ok: true, handle });
    await expect(engine.handle('figure.list', {})).resolves.toEqual({ figures: [] });
    expect(pushes).toContainEqual({ channel: 'figure.closed', payload: { handle } });

    await engine.handle('term.input', { line: 'surf(peaks)' });
    const after = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    expect(after.figures).toHaveLength(1);
  });

  it('restores a mock reference after compact rotation and keeps later state reads in sync', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    const handle = list.figures[0].handle;
    const initial = (await engine.handle('figure.getDisplayList', { handle })) as {
      view: number[];
    };
    const action = (request: Record<string, unknown>) =>
      engine.handle('figure.action', { handle, request });
    await engine.handle('figure.setView', { handle, azimuth: 45, elevation: 20 });
    await action({ action: 'restore' });
    const restored = (await action({ action: 'state' })) as {
      state: { axes: { View: number[] }[] };
    };
    expect(restored.state.axes[0].View).toEqual(initial.view);
    await action({ action: 'view', azimuth: 30, elevation: 10 });
    await action({ action: 'reference' });
    await action({ action: 'zoom', factor: 2 });
    await action({ action: 'properties', properties: { XGrid: 'on' } });
    const final = (await action({ action: 'restore' })) as {
      state: { axes: { View: number[]; XGrid: string; CameraViewAngle: number }[] };
    };
    expect(final.state.axes[0]).toMatchObject({ View: [30, 10], XGrid: 'on', CameraViewAngle: 10 });
  });

  it('figure.setView records the rotation and returns a fresh display list', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    const handle = list.figures[list.figures.length - 1].handle;
    const dl = (await engine.handle('figure.setView', { handle, azimuth: 45, elevation: 20 })) as {
      view?: [number, number];
    };
    expect(dl.view).toEqual([45, 20]);
    expect(engine.lastView).toEqual({ azimuth: 45, elevation: 20, axesHandle: 0 });
  });

  it('figure.setView records the targeted subplot axesHandle', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    const handle = list.figures[list.figures.length - 1].handle;
    await engine.handle('figure.setView', { handle, azimuth: 10, elevation: 5, axesHandle: 42 });
    expect(engine.lastView).toEqual({ azimuth: 10, elevation: 5, axesHandle: 42 });
  });

  it('routes figure key events only to an existing figure', async () => {
    await engine.handle('term.input', { line: 'surf(peaks)' });
    const list = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    const handle = list.figures[list.figures.length - 1].handle;
    const payload = {
      handle,
      pressed: true,
      character: 'w',
      key: 'W',
      shift: false,
      control: false,
      alt: false,
      meta: false,
    };

    await expect(engine.handle('figure.keyEvent', payload)).resolves.toEqual({ ok: true });
    expect(
      (window as unknown as { __mockLastFigureKeyEvent?: unknown }).__mockLastFigureKeyEvent
    ).toEqual(payload);
    await expect(engine.handle('figure.keyEvent', { ...payload, handle: -1 })).resolves.toEqual({
      ok: false,
    });
  });

  it('reads and writes a variable cell (round-trip persists)', async () => {
    await engine.handle('var.setCell', { name: 'A', row: 0, col: 0, value: 99 });
    const block = (await engine.handle('var.getBlock', {
      name: 'A',
      row0: 0,
      col0: 0,
      rows: 1,
      cols: 1,
    })) as {
      cells: number[][];
    };
    expect(block.cells[0][0]).toBe(99);
  });

  it('publishes the complete lifecycle of progress dialogs', async () => {
    await engine.handle('term.input', {
      line: "p = uiprogressdlg(1, 'Title', 'Import', 'Message', 'Reading', 'Value', 0.25)",
    });
    await Promise.resolve();

    let events = pushes.filter((p) => p.channel === 'dialog.progress');
    expect(events.at(-1)?.payload).toMatchObject({
      visible: true,
      title: 'Import',
      message: 'Reading',
      value: 25,
      minimum: 0,
      maximum: 100,
      indeterminate: false,
    });

    await engine.handle('term.input', { line: "set(p, 'value', 60)" });
    await engine.handle('term.input', { line: "set(p, 'labelText', 'Writing')" });
    await engine.handle('term.input', { line: "set(p, 'maximum', 0)" });
    await Promise.resolve();
    events = pushes.filter((p) => p.channel === 'dialog.progress');
    expect(events.at(-1)?.payload).toMatchObject({
      visible: true,
      message: 'Writing',
      value: 60,
      indeterminate: true,
    });

    await engine.handle('term.input', { line: 'delete(p)' });
    await Promise.resolve();
    events = pushes.filter((p) => p.channel === 'dialog.progress');
    expect(events.at(-1)?.payload).toMatchObject({ visible: false });
  });

  it('serves desktop filesystem, editor, feed and package-manager RPCs', async () => {
    await expect(engine.handle('app.capabilities', {})).resolves.toMatchObject({
      nflow: true,
      packageManager: true,
    });
    await expect(engine.handle('diagnostics.info', {})).resolves.toMatchObject({
      backend: { name: 'mock' },
    });
    await engine.handle('prefs.save', { values: { theme: 'dark' } });
    await expect(engine.handle('prefs.load', {})).resolves.toMatchObject({
      values: { theme: 'dark' },
    });
    await expect(
      engine.handle('newsfeed.list', { url: 'https://example.test/feed' })
    ).resolves.toMatchObject({
      feed: { items: expect.any(Array) },
    });
    await expect(engine.handle('tool.dispatch', { method: 'snapshot' })).resolves.toMatchObject({
      ok: true,
      list: { ok: true },
    });

    await engine.handle('fs.create', { path: 'data', kind: 'dir' });
    await engine.handle('fs.create', { path: 'data/input.m', content: 'x = 1;' });
    await engine.handle('fs.upload', { path: '/workspace/data/upload.txt', data: 'upload' });
    await expect(engine.handle('fs.list', { path: '/workspace/data' })).resolves.toMatchObject({
      entries: expect.arrayContaining([expect.objectContaining({ name: 'input.m' })]),
    });
    await expect(
      engine.handle('fs.download', { path: '/workspace/data/upload.txt' })
    ).resolves.toMatchObject({
      name: 'upload.txt',
      data: 'upload',
    });
    await expect(
      engine.handle('editor.open', { path: '/workspace/data/input.m' })
    ).resolves.toMatchObject({
      language: 'nelson',
      content: 'x = 1;',
    });
    await engine.handle('editor.save', { path: 'data/input.m', content: 'bug' });
    await expect(
      engine.handle('code.analyze', { path: 'data/input.m', source: 'bug' })
    ).resolves.toMatchObject({
      diagnostics: [expect.objectContaining({ severity: 'error' })],
    });
  });

  it('drives dialogs, mock demos and specialized workspace values', async () => {
    const command = async (line: string): Promise<void> => {
      await engine.handle('term.input', { line });
      await Promise.resolve();
    };
    await command('inputdlg');
    expect(pushes.at(-1)?.channel).toBe('dialog.show');
    await engine.handle('dialog.reply', { ok: true, values: ['Allan'] });
    await command('uialert');
    await command('msgbox');
    await command('uisetfont');
    await command('uisetcolor');
    await command('uigetfile');
    await command('listdlg');
    await command('uiconfirm');
    expect(pushes.some((push) => push.channel === 'dialog.message')).toBe(true);

    await command('struct_demo');
    await command('table_demo');
    await command('fh_demo');
    await command('structarr_demo');
    await command('str_demo');
    await expect(engine.handle('var.open', { name: 'st' })).resolves.toMatchObject({
      kind: 'struct',
    });
    await expect(engine.handle('var.open', { name: 'tb' })).resolves.toMatchObject({
      kind: 'table',
    });
    await expect(engine.handle('var.open', { name: 'fh' })).resolves.toMatchObject({
      kind: 'text',
    });
    await expect(
      engine.handle('var.getBlock', { name: 'sa', row0: 0, col0: 0, rows: 2, cols: 2 })
    ).resolves.toMatchObject({
      cells: [
        ['a', '<missing>'],
        ['c', 'd'],
      ],
    });
    await expect(
      engine.handle('var.setNested', {
        name: 'da',
        kind: 'struct',
        row: 0,
        col: 0,
        value: "'changed'",
      })
    ).resolves.toEqual({ ok: true });

    await command('uidemo');
    await command('appdemo');
    await command('animate_demo');
    const figures = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    expect(figures.figures.length).toBeGreaterThanOrEqual(3);
  });

  it('maintains editor breakpoints and debugger commands', async () => {
    const file = '/workspace/demo.m';
    await expect(
      engine.handle('debugger.toggleBreakpoint', { file, line: 3 })
    ).resolves.toMatchObject({
      added: true,
      lines: [3],
    });
    await expect(
      engine.handle('debugger.setBreakpoint', { file, line: 5, condition: 'x > 0' })
    ).resolves.toMatchObject({
      lines: [3, 5],
    });
    await expect(
      engine.handle('debugger.setBreakpoint', { file, line: 7, condition: '>>>' })
    ).resolves.toMatchObject({
      error: expect.stringContaining('syntax error'),
    });
    await engine.handle('debugger.setAllEnabled', { file, enabled: false });
    await engine.handle('debugger.moveBreakpoints', { file, moves: [{ from: 5, to: 6 }] });
    await expect(engine.handle('debugger.listBreakpoints', {})).resolves.toMatchObject({
      breakpoints: expect.arrayContaining([expect.objectContaining({ line: 6, enabled: false })]),
    });
    await engine.handle('debugger.setErrorBreakpoints', { error: true, caughtError: true });
    await expect(
      engine.handle('debugger.command', { cmd: 'runToLine', file, line: 2 })
    ).resolves.toEqual({ ok: true });
    await expect(engine.handle('debugger.evaluate', { expr: 'A' })).resolves.toMatchObject({
      ok: true,
    });
    await expect(engine.handle('debugger.command', { cmd: 'step' })).resolves.toEqual({ ok: true });
    await expect(engine.handle('debugger.command', { cmd: 'quit' })).resolves.toEqual({ ok: true });
    await expect(
      engine.handle('debugger.removeAllBreakpoints', { file: '' })
    ).resolves.toMatchObject({
      breakpoints: [],
    });
  });

  it('captures notebook cells, including figures and errors, without leaving desktop figures open', async () => {
    const result = (await engine.handle('notebook.run', {
      code: 'value = 3\nsurf(peaks)',
    })) as {
      ok: boolean;
      output: string;
      figures: { handle: number; image: string }[];
    };
    expect(result).toMatchObject({ ok: true });
    expect(result.output).toContain('value =');
    expect(result.figures).toHaveLength(1);
    expect(result.figures[0].image).toMatch(/^data:image\/svg\+xml/);
    await expect(engine.handle('figure.list', {})).resolves.toEqual({ figures: [] });

    const failure = (await engine.handle('notebook.run', { code: 'not_a_variable' })) as {
      ok: boolean;
      errorId: string;
      errorMessage: string;
    };
    expect(failure).toMatchObject({
      ok: false,
      errorId: 'Nelson:Notebook:error',
      errorMessage: expect.stringContaining('not_a_variable'),
    });
  });

  it('services auxiliary RPCs, history and shell errors consistently', async () => {
    await expect(engine.handle('app.heartbeat', {})).resolves.toEqual({ ok: true });
    await expect(engine.handle('term.resize', { cols: 90, rows: 30 })).resolves.toEqual({
      ok: true,
    });
    await engine.handle('term.sync', {});
    await Promise.resolve();
    expect(pushes.some((push) => push.channel === 'term.prompt')).toBe(true);
    await engine.handle('term.input', { line: '2' });
    await Promise.resolve();
    await expect(engine.handle('history.clear', {})).resolves.toEqual({ ok: true });
    await expect(engine.handle('history.list', {})).resolves.toEqual({ entries: [] });
    await expect(engine.handle('term.interrupt', {})).resolves.toEqual({ interrupted: true });

    await expect(engine.handle('examples.list', {})).resolves.toMatchObject({
      groups: expect.arrayContaining([expect.objectContaining({ name: 'graphics' })]),
    });
    await expect(engine.handle('help.text', { name: 'plot' })).resolves.toMatchObject({
      text: expect.stringContaining('plot'),
    });
    await expect(engine.handle('help.text', {})).resolves.toMatchObject({
      text: expect.stringContaining('Type a function name'),
    });
    await expect(engine.handle('tool.dispatch', { method: 'i18n' })).resolves.toMatchObject({
      locale: 'en_US',
    });
    await expect(engine.handle('tool.dispatch', { method: 'updates' })).resolves.toEqual({
      count: 0,
    });
    await expect(engine.handle('tool.dispatch', { method: 'unknown' })).resolves.toMatchObject({
      ok: false,
    });
    await expect(engine.handle('shell.run', {})).resolves.toMatchObject({
      output: '',
      exitCode: 0,
    });
    await expect(engine.handle('shell.run', { command: 'dir', cwd: '/tmp' })).resolves.toEqual({
      output: '[mock] dir\n',
      cwd: '/tmp',
      exitCode: 0,
    });
    await expect(engine.handle('profile.control', { action: 'invalid' })).rejects.toThrow(
      'invalid profiler action'
    );
    await expect(engine.handle('unknown.method', {})).rejects.toThrow('unknown method');
  });

  it('evaluates expressions, editable variable kinds and command aliases', async () => {
    const command = async (line: string): Promise<void> => {
      await engine.handle('term.input', { line });
      await Promise.resolve();
    };
    await command("caption = 'hello'");
    await command('matrix = zeros(2, 3)');
    await command('onesMatrix = ones(2)');
    await command('eyeMatrix = eye(2)');
    await command('magicMatrix = magic(2)');
    await command('values = linspace(0, 1, 2)');
    await command('quotient = 6 / 2');
    await command('s = surf(peaks)');
    await command("run('/workspace/test.m')");
    await command("editor('/workspace/test.m')");

    await expect(engine.handle('var.open', { name: 'caption' })).resolves.toMatchObject({
      kind: 'char',
    });
    await engine.handle('var.replace', { name: 'caption', values: [['changed']] });
    await expect(
      engine.handle('var.getBlock', { name: 'caption', row0: 0, col0: 0, rows: 1, cols: 1 })
    ).resolves.toMatchObject({ cells: [['changed']] });
    await engine.handle('var.replace', { name: 'matrix', values: [[1, 'bad'], [3]] });
    await expect(
      engine.handle('var.getBlock', { name: 'matrix', row0: 0, col0: 0, rows: 2, cols: 2 })
    ).resolves.toMatchObject({
      cells: [
        [1, 0],
        [3, 0],
      ],
    });
    await expect(
      engine.handle('var.setCell', { name: 'matrix', row: 0, col: 0, value: 'not a number' })
    ).rejects.toThrow('Value must be numeric');

    await command('str_demo');
    await engine.handle('var.replace', { name: 'sa', values: [['first'], ['second', 'third']] });
    await expect(
      engine.handle('var.getBlock', { name: 'sa', row0: 0, col0: 0, rows: 2, cols: 2 })
    ).resolves.toMatchObject({
      cells: [
        ['first', ''],
        ['second', 'third'],
      ],
    });
    await expect(
      engine.handle('var.setNested', { name: 'matrix', kind: 'struct', row: 0, col: 0, value: 'x' })
    ).rejects.toThrow('not editable');

    await expect(engine.handle('completion.request', { line: 's.V' })).resolves.toMatchObject({
      prefix: 'V',
      builtin: expect.arrayContaining(['Visible']),
    });
    expect(pushes.some((push) => push.channel === 'editor.show')).toBe(true);
    expect(
      pushes.some(
        (push) =>
          push.channel === 'term.output' &&
          (push.payload as { text: string }).text.includes('[run]')
      )
    ).toBe(true);
  });

  it('round-trips interactive figure actions, controls and debugger commands', async () => {
    const command = async (line: string): Promise<void> => {
      await engine.handle('term.input', { line });
      await Promise.resolve();
    };
    await command('uidemo');
    const figures = (await engine.handle('figure.list', {})) as { figures: { handle: number }[] };
    const handle = figures.figures[0].handle;
    await expect(engine.handle('uihtml.pull', { handle })).resolves.toMatchObject({ events: [] });
    await engine.handle('uicontrol.action', { handle: 9002, value: 1, text: '' });
    await engine.handle('uicontrol.action', { handle: 9004, value: 2, text: '' });
    const list = (await engine.handle('figure.getDisplayList', { handle })) as {
      controls: { handle: number; value: number }[];
    };
    expect(list.controls.find((control) => control.handle === 9002)?.value).toBe(1);
    expect(list.controls.find((control) => control.handle === 9004)?.value).toBe(2);
    await expect(engine.handle('figure.event', { handle, type: 'mouse', dx: 4 })).resolves.toEqual({
      ok: true,
    });
    await expect(
      engine.handle('figure.event', { handle, type: 'wheel', delta: -1 })
    ).resolves.toEqual({
      ok: true,
    });
    await expect(engine.handle('figure.event', { handle: -1, type: 'mouse' })).resolves.toEqual({
      ok: false,
    });
    await expect(engine.handle('figure.mouseEvent', { handle: -1 })).resolves.toMatchObject({
      ok: false,
    });
    await engine.handle('figure.setSize', { handle, width: 300, height: 200 });
    await expect(
      engine.handle('figure.setWindowSize', { handle, width: 300, height: 200 })
    ).resolves.toEqual({
      ok: true,
    });
    await expect(
      engine.handle('figure.pan', { handle, dxFrac: 0.2, dyFrac: -0.1 })
    ).resolves.toMatchObject({
      width: 300,
      height: 200,
    });
    await expect(engine.handle('figure.action', { handle: -1, request: {} })).rejects.toThrow(
      'Figure is unavailable'
    );

    await command('dbg_demo');
    await command('dbstep');
    await expect(engine.handle('debugger.state', {})).resolves.toMatchObject({
      paused: true,
      reason: 'step',
    });
    await command('dbcont');
    await expect(engine.handle('debugger.state', {})).resolves.toMatchObject({ paused: false });
    await command('dbg_error_demo');
    await command('dbstep');
    await expect(engine.handle('debugger.state', {})).resolves.toMatchObject({ paused: false });
  });
});
//=============================================================================
vi.mock('../../src/rpc/client', () => ({}));
//=============================================================================
