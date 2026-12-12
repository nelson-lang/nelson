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
d = tempname();
mkdir(d);
cleanup = onCleanup(@() rmdir(d, 's'));
previous = warning('off', 'Nelson:hgsave:deprecated');
restore = onCleanup(@() warning(previous));
%=============================================================================
% a figure saved and loaded keeps its state
f = figure('Visible', 'off', 'Name', 'src');
plot(1:3);
hgsave(f, fullfile(d, 'a'));
assert_istrue(isfile(fullfile(d, 'a.fig')));
h = hgload(fullfile(d, 'a'));
assert_istrue(isgraphics(h, 'figure'));
assert_isequal(h.Name, 'src');
assert_isequal(char(h.Visible), 'off');
assert_isequal(numel(findobj(h, 'Type', 'line')), 1);
close(h);
%=============================================================================
% properties set on load, former values returned
[h2, old] = hgload(fullfile(d, 'a.fig'), struct('Name', 'new'));
assert_isequal(h2.Name, 'new');
assert_istrue(iscell(old));
assert_isequal(size(old), [1 1]);
assert_isequal(old{1}.Name, 'src');
close(h2);
%=============================================================================
% axes saved alone come back in a new figure
ax = f.CurrentAxes;
hgsave(ax, fullfile(d, 'b.fig'));
hb = hgload(fullfile(d, 'b.fig'));
assert_istrue(isgraphics(hb, 'axes'));
assert_istrue(isgraphics(hb.Parent, 'figure'));
assert_isequal(numel(findobj(hb, 'Type', 'line')), 1);
close(hb.Parent);
%=============================================================================
% the current figure, and several figures
set(0, 'CurrentFigure', f);
hgsave(fullfile(d, 'c.fig'));
hc = hgload(fullfile(d, 'c.fig'));
assert_istrue(isgraphics(hc, 'figure'));
close(hc);
f2 = figure('Visible', 'off');
hgsave([f, f2], fullfile(d, 'd.fig'));
hd = hgload(fullfile(d, 'd.fig'));
assert_isequal(numel(hd), 2);
close(hd);
%=============================================================================
% hgsave warns that savefig replaces it
lastwarn('');
warning('on', 'Nelson:hgsave:deprecated');
hgsave(f, fullfile(d, 'e.fig'));
[~, id] = lastwarn();
assert_isequal(id, 'Nelson:hgsave:deprecated');
warning('off', 'Nelson:hgsave:deprecated');
%=============================================================================
assert_checkerror('hgsave(ax, fullfile(d, ''f.fig''), ''bad'')', 'Invalid option.');
assert_checkerror('hgload(fullfile(d, ''a.fig''), 3)', 'Structure of property values expected.');
close([f, f2]);
%=============================================================================
