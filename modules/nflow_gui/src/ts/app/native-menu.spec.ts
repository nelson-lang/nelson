//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, expect, test, vi } from 'vitest';
import type { NativeMenuDescriptor } from '@nelson/native-menu';
import {
  installNFlowNativeMenu,
  nflowNativeMenuDescriptor,
  pageMenuDescriptor,
  refreshNFlowNativeMenu,
} from './native-menu.js';
//=============================================================================
function setMessageHandler(postMessage: ReturnType<typeof vi.fn>): void {
  Object.defineProperty(window, 'webkit', {
    configurable: true,
    value: { messageHandlers: { webuiNativeMenu: { postMessage } } },
  });
}
//=============================================================================
afterEach(() => {
  Reflect.deleteProperty(window, 'webkit');
  Reflect.deleteProperty(window, 'webuiNativeMenu');
  document.body.replaceChildren();
  localStorage.clear();
  vi.useRealTimers();
});
//=============================================================================
// the menu bar of the page, with every kind of item it has
const PAGE_MENUS = `
<div class="titlebar"><div class="titlebar-center"><div class="menubar">
  <div class="menubar-item" data-menu="file"><span>File</span>
    <div class="menubar-dropdown">
      <div class="menubar-item" data-action="new"><span>New</span><span class="shortcut">Ctrl+N</span></div>
      <div class="menubar-divider"></div>
      <div class="menubar-item"><span>Open Recent</span>
        <div class="menubar-dropdown" id="menu-open-recent-list"></div>
      </div>
      <div id="menu-local-files" hidden>
        <div class="menubar-divider"></div>
        <div class="menubar-item" data-action="importFromComputer"><span>Import from This Computer...</span></div>
      </div>
      <div class="menubar-divider"></div>
      <div class="menubar-item" data-action="exit"><span>Exit</span><span class="shortcut">Ctrl+Q</span></div>
    </div>
  </div>
  <div class="menubar-item" data-menu="help"><span>Help</span>
    <div class="menubar-dropdown">
      <div class="menubar-item" id="selectedBlockHelpAction" data-action="selectedBlockHelp"><span>Selected Block Help</span><span class="shortcut">F1</span></div>
    </div>
  </div>
</div><div id="titlebarDocumentName" class="titlebar-title">model.nflow</div></div></div>`;
//=============================================================================
test('keeps the title bar of the page on a host without a native menu bar', () => {
  document.body.innerHTML = '<div class="titlebar"></div>';
  expect(installNFlowNativeMenu()).toBe(false);
  expect(document.querySelector<HTMLElement>('.titlebar')?.style.display).toBe('');
});
//=============================================================================
test('shows the menus of the page in a bar of the window and follows them', async () => {
  vi.useFakeTimers();
  const postMessage = vi.fn();
  Object.defineProperty(window, 'webuiNativeMenu', {
    configurable: true,
    value: { placement: 'window', postMessage },
  });
  localStorage.setItem('nf-recent-files-v1', JSON.stringify(['/tmp/example.nflow']));
  document.body.innerHTML = PAGE_MENUS;

  expect(installNFlowNativeMenu()).toBe(true);
  expect(document.querySelector<HTMLElement>('.titlebar')?.style.display).toBe('none');
  // no menu of the application, the hidden group left out, the recent files filled in and
  // the help of a block grayed while no block is selected
  expect(postMessage).toHaveBeenLastCalledWith({
    type: 'set',
    scheme: 'light',
    menus: [
      {
        label: 'File',
        items: [
          { label: 'New', enabled: true, action: 'new', shortcut: 'Ctrl+N' },
          { separator: true },
          {
            label: 'Open Recent',
            enabled: true,
            items: [
              {
                label: 'example.nflow',
                enabled: true,
                action: 'openRecent:%2Ftmp%2Fexample.nflow',
              },
              { separator: true },
              { label: 'Clear Recently Opened files...', enabled: true, action: 'clearRecent' },
            ],
          },
          { separator: true },
          { label: 'Exit', enabled: true, action: 'exit', shortcut: 'Ctrl+Q' },
        ],
      },
      {
        label: 'Help',
        items: [
          {
            label: 'Selected Block Help',
            enabled: false,
            action: 'selectedBlockHelp',
            shortcut: 'F1',
          },
        ],
      },
    ],
  });

  // the page changes an item with no input of the user: the bar follows
  const published = postMessage.mock.calls.length;
  const first = document.querySelector('[data-action="new"] span');
  if (first) first.textContent = 'Nouveau';
  await vi.advanceTimersByTimeAsync(100);
  expect(postMessage).toHaveBeenCalledTimes(published + 1);
  expect(pageMenuDescriptor().menus[1].items[0].label).toBe('Nouveau');
  // an input that changes no menu tells the host nothing, and reading the menus, which
  // brings two of them up to date in the page, starts no other reading
  window.dispatchEvent(new Event('keyup'));
  await vi.advanceTimersByTimeAsync(1000);
  expect(postMessage).toHaveBeenCalledTimes(published + 1);
  expect(vi.getTimerCount()).toBe(0);
  // a file opened since: its list is read again as the pointer leaves the page for the bar
  localStorage.setItem(
    'nf-recent-files-v1',
    JSON.stringify(['/tmp/other.nflow', '/tmp/example.nflow'])
  );
  document.documentElement.dispatchEvent(new Event('pointerleave'));
  expect(postMessage).toHaveBeenCalledTimes(published + 2);
  const sent = postMessage.mock.lastCall?.[0] as NativeMenuDescriptor;
  expect(sent.menus[0].items[2].items?.[0].label).toBe('other.nflow');
  await vi.advanceTimersByTimeAsync(1000);
  expect(postMessage).toHaveBeenCalledTimes(published + 2);
  expect(vi.getTimerCount()).toBe(0);
  // the group of the page shows: its items come in
  document.getElementById('menu-local-files')?.removeAttribute('hidden');
  await vi.advanceTimersByTimeAsync(100);
  expect(postMessage).toHaveBeenCalledTimes(published + 3);
  expect(refreshNFlowNativeMenu()).toBe(true);
  expect(postMessage).toHaveBeenCalledTimes(published + 3);
});
//=============================================================================
test('publishes the NFlow menu and removes its duplicate title bar', () => {
  const postMessage = vi.fn();
  setMessageHandler(postMessage);
  localStorage.setItem('nf-recent-files-v1', JSON.stringify(['/tmp/example.nflow']));
  document.body.innerHTML = '<div class="titlebar"></div>';

  expect(installNFlowNativeMenu()).toBe(true);
  expect(document.querySelector<HTMLElement>('.titlebar')?.style.display).toBe('none');
  expect(postMessage).toHaveBeenCalledWith(
    expect.objectContaining({
      type: 'set',
      menus: expect.arrayContaining([
        expect.objectContaining({ label: 'NFlow' }),
        expect.objectContaining({ label: 'File' }),
      ]),
    })
  );

  const fileMenu = nflowNativeMenuDescriptor().menus.find((menu) => menu.label === 'File');
  const recentMenu = fileMenu?.items.find((item) => item.label === 'Open Recent');
  expect(recentMenu?.items).toContainEqual(
    expect.objectContaining({
      label: 'example.nflow',
      action: 'openRecent:%2Ftmp%2Fexample.nflow',
    })
  );
});
//=============================================================================
