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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = get(groot, 'ScreenSize');
% 8 pixels from the screen edges; the title bar, menus and toolbar stand 72 pixels above
movegui(f, 'southwest');
assert_isequal(f.Position, [s(1) + 8, s(2) + 8, 560, 420]);
movegui(f, 'northeast');
assert_isequal(f.Position, [s(1) + s(3) - 8 - 560, s(2) + s(4) - 8 - 72 - 420, 560, 420]);
movegui(f, 'center');
assert_isequal(f.Position(1:2), [s(1) + (s(3) - 560) / 2, s(2) + (s(4) - 492) / 2]);
movegui(f, [50 60]);
assert_isequal(f.Position(1:2), [s(1) + 58, s(2) + 68]);
movegui(f, [-50 -60]);
assert_isequal(f.Position(1:2), [s(1) + s(3) - 58 - 560, s(2) + s(4) - 68 - 72 - 420]);
movegui(f, [10.4 20.6]);
assert_isequal(f.Position(1:2), [s(1) + 18, s(2) + 29]);
% onscreen keeps 46 pixels from the edges
f.Position = [-5000 5000 560 420];
movegui(f);
assert_isequal(f.Position, [s(1) + 46, s(2) + s(4) - 46 - 72 - 420, 560, 420]);
f.Position = [100 100 560 420];
movegui(f, 'onscreen');
assert_isequal(f.Position, [100 100 560 420]);
close(f);
%=============================================================================
% the window decorations follow the menu bar and the toolbar
f = figure('Visible', 'off', 'Position', [100 100 560 420], 'MenuBar', 'none');
movegui(f, 'north');
assert_isequal(f.Position(2), s(2) + s(4) - 8 - 23 - 420);
f.ToolBar = 'figure';
movegui(f, 'north');
assert_isequal(f.Position(2), s(2) + s(4) - 8 - 50 - 420);
close(f);
%=============================================================================
% other units are kept; a child moves its figure
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
f.Units = 'normalized';
movegui(f, 'west');
assert_isequal(f.Units, 'normalized');
f.Units = 'pixels';
assert_isapprox(f.Position(1), s(1) + 8, 0, 1e-6);
p = uipanel(f);
movegui(p, 'south');
assert_isequal(f.Position(2), s(2) + 8);
figure(f);
movegui('east');
assert_isequal(f.Position(1), s(1) + s(3) - 8 - 560);
close(f);
%=============================================================================
f = figure('Visible', 'off');
assert_checkerror('movegui(f, ''middle'')', 'Unrecognized position.', 'Nelson:movegui:unrecognizedPosition');
assert_checkerror('movegui(f, [1 2 3])', 'Unrecognized input argument.', 'Nelson:movegui:unrecognizedInput');
assert_checkerror('movegui(5, ''center'')', 'Unrecognized input argument.', 'Nelson:movegui:unrecognizedInput');
close(f);
%=============================================================================
