%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% LevelList and LevelStep given turn their mode to manual; a mode set to 'auto'
% afterwards, or given with them, computes the levels again.
%=============================================================================
f = figure('Visible', 'off');
[X, Y, Z] = peaks(30);
[~, c] = contour(X, Y, Z, [-2 0 2]);
assert_isequal(c.LevelList, [-2 0 2]);
assert_isequal(c.LevelListMode, 'manual');
c.LevelListMode = 'auto';
assert_isequal(c.LevelList, -6:2:8);
assert_isequal(c.LevelListMode, 'auto');
c.LevelStep = 3;
assert_isequal(c.LevelList, -6:3:6);
assert_isequal(c.LevelStepMode, 'manual');
c.LevelStepMode = 'auto';
assert_isequal(c.LevelList, -6:2:8);
assert_isequal(c.LevelStep, 2);
c.LevelList = [1 2];
assert_isequal(c.LevelListMode, 'manual');
c.LevelListMode = 'auto';
assert_isequal(c.LevelList, -6:2:8);
[~, c2] = contour(X, Y, Z, 'LevelList', [1 2], 'LevelListMode', 'auto');
assert_isequal(c2.LevelList, -6:2:8);
assert_isequal(c2.LevelListMode, 'auto');
[~, c3] = contour(X, Y, Z, 'LevelStep', 4, 'LevelStepMode', 'auto');
assert_isequal(c3.LevelStepMode, 'auto');
assert_isequal(c3.LevelStep, 2);
close(f);
%=============================================================================
