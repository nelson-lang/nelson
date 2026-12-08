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
% figure NextPlot 'new': the next plot goes to a new figure (reference behavior).
%=============================================================================
close all
f = figure('Visible', 'off');
f.NextPlot = 'new';
assert_isequal(f.NextPlot, 'new');
plot(1:3);
figs = findall(groot, 'Type', 'figure');
assert_isequal(numel(figs), 2);
assert_isfalse(isequal(gcf(), f));
assert_isequal(numel(f.Children), 0);
g = gcf();
assert_isequal(g.NextPlot, 'add');
% the new figure is current: the next plot goes there
plot(1:3);
assert_isequal(numel(findall(groot, 'Type', 'figure')), 2);
close all
%=============================================================================
% an explicit axes target is used as it is
f = figure('Visible', 'off');
f.NextPlot = 'new';
ax = axes(f);
plot(ax, 1:3);
assert_isequal(numel(findall(groot, 'Type', 'figure')), 1);
close all
%=============================================================================
% newplot without argument
f = figure('Visible', 'off');
f.NextPlot = 'new';
h = newplot();
assert_isequal(numel(findall(groot, 'Type', 'figure')), 2);
assert_isfalse(isequal(ancestor(h, 'figure'), f));
close all
%=============================================================================
% axes do not take 'new'
f = figure('Visible', 'off');
ax = axes(f);
assert_istrue(setFails(ax, 'NextPlot', 'new'));
close all
%=============================================================================
function failed = setFails(h, name, value)
  failed = false;
  try
    set(h, name, value);
  catch
    failed = true;
  end
end
%=============================================================================
