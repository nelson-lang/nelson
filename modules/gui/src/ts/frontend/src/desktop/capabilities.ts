//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useSyncExternalStore } from 'react';
import { rpc } from '../rpc/client';
import type { AppCapabilitiesResult, ConfigUrls } from '../rpc/types';
import { t, tf } from '../i18n';
import { DEFAULT_CONFIG_URLS } from './configUrls';
//=============================================================================
const unavailable: AppCapabilitiesResult = {
  nflow: false,
  assistant: false,
  packageManager: false,
};
let capabilities = unavailable;
const listeners = new Set<() => void>();
//=============================================================================
// What this page is from client.role: the desktop, one figure window or the Notebook window.
// 'export' is the window that only draws pictures: it loads the figure page.
export type ClientRole = 'desktop' | 'figure' | 'notebook' | 'export';
let clientRole: ClientRole = 'desktop';
export function setClientRole(role: ClientRole | undefined): void {
  if (role === 'desktop' || role === 'figure' || role === 'notebook') clientRole = role;
}
//=============================================================================
export function getClientRole(): ClientRole {
  return clientRole;
}
export function getDesktopCapabilities(): AppCapabilitiesResult {
  return capabilities;
}
//=============================================================================
// AI assistant UI gate (NELSON_ASSISTANT_AI=1, off by default). False until the
// first app.capabilities poll resolves, so the assistant stays hidden on boot.
export function isAssistantUiEnabled(): boolean {
  return capabilities.assistant === true;
}
//=============================================================================
/** React view of the assistant gate, updated when the capabilities change. */
export function useAssistantUiEnabled(): boolean {
  return useSyncExternalStore(subscribeDesktopCapabilities, isAssistantUiEnabled);
}
//=============================================================================
export function subscribeDesktopCapabilities(listener: () => void): () => void {
  listeners.add(listener);
  return () => listeners.delete(listener);
}
//=============================================================================
export function setDesktopCapabilities(next: AppCapabilitiesResult): void {
  // The launch mode is fixed for the session, so never let a poll that comes
  // back without it (or as 'none' during a reconnect) clobber a concrete value
  // already learned from client.role or an earlier poll.
  const launchMode =
    next.launchMode && next.launchMode !== 'none' ? next.launchMode : capabilities.launchMode;
  capabilities = {
    nflow: !!next.nflow,
    assistant: !!next.assistant,
    packageManager: !!next.packageManager,
    packageUpdates: updatesCount(next.packageUpdates),
    launchMode,
    // URLs are fixed for the session: keep the ones already learned if a later
    // poll comes back without them.
    urls: next.urls ?? capabilities.urls,
  };
  listeners.forEach((listener) => listener());
}
//=============================================================================
// External URLs from etc/defaults.conf (engine-authoritative via app.capabilities),
// falling back to the bundled defaults until the first poll resolves.
export function getConfigUrls(): ConfigUrls {
  return { ...DEFAULT_CONFIG_URLS, ...(capabilities.urls ?? {}) };
}
//=============================================================================
// client.role can report the launch mode before app.capabilities does. Missing
// the native webview mode would dock new figures that should open in windows.
export function setLaunchMode(launchMode: AppCapabilitiesResult['launchMode']): void {
  if (!launchMode || capabilities.launchMode === launchMode) return;
  capabilities = { ...capabilities, launchMode };
  listeners.forEach((listener) => listener());
}
//=============================================================================
export function setPackageUpdates(count: unknown): void {
  capabilities = { ...capabilities, packageUpdates: updatesCount(count) };
  listeners.forEach((listener) => listener());
}
//=============================================================================
export function packageManagerTitle(count: number | undefined): string {
  return count ? tf('Package Manager (%1)', count) : t('&Package Manager');
}
//=============================================================================
export function packageUpdatesBadge(count: number | undefined): string {
  if (!count) return '';
  return count > 9 ? '9+' : String(count);
}
//=============================================================================
function updatesCount(value: unknown): number {
  const count = Math.floor(Number(value));
  return Number.isFinite(count) && count > 0 ? count : 0;
}
//=============================================================================
export async function refreshDesktopCapabilities(): Promise<boolean> {
  try {
    setDesktopCapabilities(await rpc<AppCapabilitiesResult>('app.capabilities'));
    return true;
  } catch {
    setDesktopCapabilities(unavailable);
    return false;
  }
}
//=============================================================================
