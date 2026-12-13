//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { NativeMenuItem } from '@nelson/native-menu';
import { t } from '../i18n';
//=============================================================================
// The name of the first menu of the menu bar of the system: the one of the application.
export const NATIVE_APPLICATION_MENU = 'Nelson';
//=============================================================================
// The items of that menu every window has: hide, hide the others, show all.
export function nativeHideItems(): NativeMenuItem[] {
  return [
    { label: t('Hide Nelson'), role: 'hide', shortcut: 'cmd+h' },
    { label: t('Hide Others'), role: 'hideOthers', shortcut: 'alt+cmd+h' },
    { label: t('Show All'), role: 'showAll' },
  ];
}
//=============================================================================
