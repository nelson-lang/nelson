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
% A line made by line() and a surface made by surface() have no data sources,
% table variables nor data tip template: the charts of plot and surf have them.
f = figure('Visible', 'off');
ax = axes(f);
%=============================================================================
l = line(ax, 1:3, 1:3);
lineMissing = {'DataTipTemplate', 'SourceTable', 'XDataSource', 'YDataSource', ...
  'ZDataSource', 'XVariable', 'YVariable', 'ZVariable'};
for k = 1:numel(lineMissing)
  assert_isfalse(isprop(l, lineMissing{k}));
  assert_isfalse(any(strcmp(fieldnames(get(l)), lineMissing{k})));
  assert_checkerror(['set(l, ''', lineMissing{k}, ''', ''x'')'], setError(lineMissing{k}));
end
assert_checkerror('get(l, ''XDataSource'')', 'Unrecognized property: XDataSource');
% the data modes stay, hidden
assert_istrue(isprop(l, 'XDataMode'));
assert_isfalse(any(strcmp(fieldnames(get(l)), 'XDataMode')));
assert_isequal(l.XDataMode, 'manual');
assert_isfalse(isprop(l, 'Primitive'));
% data tips still work on it, with fixed rows
dt = datatip(l, 2, 2);
assert_isequal(dt.DataIndex, 2);
%=============================================================================
assert_checkerror('line(ax, ''XData'', 1:3, ''YData'', 1:3, ''XDataSource'', ''x'')', setError('XDataSource'));
l2 = line(ax, 'XData', 1:3, 'YData', 1:3);
assert_isfalse(isprop(l2, 'YDataSource'));
%=============================================================================
p = plot(ax, 1:3);
for k = 1:numel(lineMissing)
  assert_istrue(isprop(p, lineMissing{k}));
end
p.YDataSource = 'y';
assert_isequal(p.YDataSource, 'y');
assert_istrue(any(strcmp(fieldnames(get(p)), 'XDataMode')));
%=============================================================================
s = surface(ax, peaks(3));
surfaceMissing = {'CDataSource', 'DataTipTemplate', 'XDataSource', 'YDataSource', 'ZDataSource'};
for k = 1:numel(surfaceMissing)
  assert_isfalse(isprop(s, surfaceMissing{k}));
  assert_isfalse(any(strcmp(fieldnames(get(s)), surfaceMissing{k})));
  assert_checkerror(['set(s, ''', surfaceMissing{k}, ''', ''x'')'], setError(surfaceMissing{k}));
end
assert_istrue(isprop(s, 'XDataMode'));
assert_istrue(any(strcmp(fieldnames(get(s)), 'XDataMode')));
%=============================================================================
s2 = surf(ax, peaks(3));
for k = 1:numel(surfaceMissing)
  assert_istrue(isprop(s2, surfaceMissing{k}));
end
%=============================================================================
delete(f);
%=============================================================================
function msg = setError(name)
  msg = ['Got error for property: ', name, newline, 'Unrecognized property: ', name];
end
%=============================================================================
