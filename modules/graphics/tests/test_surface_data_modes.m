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
% The low-level surface fills XData, YData and CData once ('manual'); surf and mesh
% keep 'auto' for the data they derive.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
s = surface(ax, peaks(5));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'manual', 'manual', 'manual'});
assert_isequal(s.XData, 1:5);
assert_isequal(s.YData, (1:5)');
assert_isequal(s.CData, s.ZData);
s.ZData = peaks(6);
assert_isequal(size(s.XData), [1 5]);
assert_isequal(size(s.CData), [5 5]);
s.CDataMode = 'auto';
assert_isequal(s.CData, s.ZData);
s = surface(ax, peaks(3), rand(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'manual', 'manual', 'manual'});
s = surface(ax, peaks(3), 'FaceColor', 'r');
assert_isequal(s.XDataMode, 'manual');
s = surface(ax, 'XData', 1:3, 'YData', 1:3, 'ZData', peaks(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'auto', 'manual', 'manual'});
s = surface(ax);
assert_isequal({s.CDataMode, s.XDataMode}, {'auto', 'auto'});
%=============================================================================
s = surf(ax, peaks(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'auto', 'auto', 'auto'});
s = surf(ax, 1:3, 1:3, peaks(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'auto', 'manual', 'manual'});
s = surf(ax, peaks(3), rand(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'manual', 'auto', 'auto'});
s = mesh(ax, peaks(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'auto', 'auto', 'auto'});
s = meshc(ax, peaks(3));
assert_isequal({s(1).CDataMode, s(1).XDataMode, s(1).YDataMode}, {'auto', 'manual', 'manual'});
s = pcolor(ax, peaks(3));
assert_isequal({s.CDataMode, s.XDataMode, s.YDataMode}, {'manual', 'manual', 'manual'});
close(f);
%=============================================================================
