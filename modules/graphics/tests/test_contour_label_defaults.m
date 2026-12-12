%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% labels read as string(level) by default; an automatic TextStep follows LevelStep
f = figure('Visible', 'off');
[X, Y, Z] = peaks(30);
[~, h] = contour(X, Y, Z);
assert_isequal(class(h.LabelFormat), 'function_handle');
assert_isequal(func2str(h.LabelFormat), 'string');
assert_isequal(h.LevelStep, 2);
assert_isequal(h.TextStep, 2);
assert_isequal(h.TextStepMode, 'auto');
h.LevelStep = 3;
assert_isequal(h.TextStep, 3);
h.TextStep = 6;
assert_isequal(h.TextStepMode, 'manual');
h.LevelStep = 1;
assert_isequal(h.TextStep, 6);
h.TextStepMode = 'auto';
assert_isequal(h.TextStep, 1);
close(f);
%=============================================================================
f = figure('Visible', 'off');
[~, h] = contourf(X, Y, Z * 100, 'ShowText', 'on');
assert_isequal(h.TextStep, h.LevelStep);
close(f);
%=============================================================================
f = figure('Visible', 'off');
[~, h] = contour(X, Y, Z, 'LevelStep', 0.5);
assert_isequal(h.TextStep, 0.5);
close(f);
%=============================================================================
