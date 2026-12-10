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
f = figure('Visible', 'off');
plot(1:10);
z = zoom(f);
assert_isequal(char(z.UseLegacyExplorationModes), 'off');
enableLegacyExplorationModes(f);
assert_isequal(char(z.UseLegacyExplorationModes), 'on');
assert_isequal(char(pan(f).UseLegacyExplorationModes), 'on');
assert_isequal(char(rotate3d(f).UseLegacyExplorationModes), 'on');
assert_isequal(char(brush(f).UseLegacyExplorationModes), 'on');
% a second call changes nothing
enableLegacyExplorationModes(f);
assert_isequal(char(z.UseLegacyExplorationModes), 'on');
% once on, it stays on
msg = 'Legacy exploration modes stay on once enabled on a figure.';
assert_checkerror('z.UseLegacyExplorationModes = ''off'';', msg, 'Nelson:graphics:legacyModesKept');
z.UseLegacyExplorationModes = true;
assert_isequal(char(z.UseLegacyExplorationModes), 'on');
% the modes still work
zoom(f, 'on');
assert_isequal(char(z.Enable), 'on');
zoom(f, 'off');
% another figure keeps its own setting
g = figure('Visible', 'off');
assert_isequal(char(zoom(g).UseLegacyExplorationModes), 'off');
close(g);
%=============================================================================
msg = 'A scalar figure object expected.';
assert_checkerror('enableLegacyExplorationModes(5)', msg, 'Nelson:graphics:scalarFigureExpected');
assert_checkerror('enableLegacyExplorationModes(gca)', msg, 'Nelson:graphics:scalarFigureExpected');
assert_checkerror('enableLegacyExplorationModes([f f])', msg, 'Nelson:graphics:scalarFigureExpected');
assert_checkerror('x = enableLegacyExplorationModes(f);', 'Too many output arguments.');
close(f);
%=============================================================================
