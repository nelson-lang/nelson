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
% hidden properties: get does not list them, they stay readable and writable
f = figure('Visible', 'off');
p = patch([0 1 1], [0 0 1], 'r');
lg = legend('a');
cb = colorbar;
ax = gca;
assert_isfalse(isfield(get(lg), 'FontSizeMode'));
assert_isfalse(isfield(get(lg), 'ItemTokenSize'));
assert_isequal(lg.ItemTokenSize, [30; 18]);
lg.ItemTokenSize = [20; 10];
assert_isequal(lg.ItemTokenSize, [20; 10]);
assert_isfalse(isfield(get(cb), 'FontSizeMode'));
assert_isequal(cb.FontSizeMode, 'auto');
assert_isfalse(isfield(get(p), 'DataTipTemplate'));
r = ax.XAxis;
fields = get(r);
hidden = {'Box', 'FontUnits', 'GridAlpha', 'GridColor', 'SecondaryLabel', 'Tag', 'TickDir', ...
  'Type', 'Units', 'UserData', 'Categories', 'ReferenceDate', 'SecondaryLabelFormat', ...
  'SecondaryLabelFormatMode', 'TickLabelFormatMode'};
for name = hidden
  assert_isfalse(isfield(fields, name{1}), name{1});
end
assert_isequal(r.Type, 'numericruler');
r.Tag = 'x';
assert_isequal(r.Tag, 'x');
close(f);
%=============================================================================
% the date settings are listed on a datetime ruler, the categories on a categorical one
f = figure('Visible', 'off');
plot(datetime(2020, 1, 1:3), 1:3);
fields = get(gca().XAxis);
assert_istrue(isfield(fields, 'ReferenceDate'));
assert_istrue(isfield(fields, 'SecondaryLabelFormat'));
assert_istrue(isfield(fields, 'TickLabelFormatMode'));
assert_isfalse(isfield(fields, 'Categories'));
close(f);
f = figure('Visible', 'off');
plot(categorical({'a', 'b', 'c'}), 1:3);
fields = get(gca().XAxis);
assert_istrue(isfield(fields, 'Categories'));
assert_isfalse(isfield(fields, 'ReferenceDate'));
close(f);
%=============================================================================
f = figure('Visible', 'off');
pc = piechart([1 2 3]);
assert_isfalse(isfield(get(pc), 'Type'));
assert_isequal(pc.Type, 'piechart');
close(f);
%=============================================================================
f = figure('Visible', 'off');
b = bubblecloud([1 2 3]);
fields = get(b);
for name = {'Tag', 'Type', 'UserData', 'Children', 'ButtonDownFcn', 'SelectionHighlight'}
  assert_isfalse(isfield(fields, name{1}), name{1});
end
assert_isequal(b.Type, 'bubblecloud');
close(f);
%=============================================================================
f = figure('Visible', 'off');
h = fimplicit3(@(x, y, z) x.^2 + y.^2 + z.^2 - 1);
fields = get(h);
for name = {'Faces', 'Vertices', 'FaceVertexCData', 'XData', 'CData', 'Clipping'}
  assert_isfalse(isfield(fields, name{1}), name{1});
end
assert_istrue(isfield(fields, 'MeshDensity'));
assert_istrue(size(h.Vertices, 2) == 3);
close(f);
%=============================================================================
