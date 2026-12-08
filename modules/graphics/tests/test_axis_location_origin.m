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
% XAxisLocation / YAxisLocation 'origin': the rulers cross at 0.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 300 300]);
ax = axes(f);
plot(ax, -5:5, (-5:5) .^ 2 - 10);
xlim(ax, [-5 5]);
ylim(ax, [-10 20]);
before = getframe(f);
ax.XAxisLocation = 'origin';
assert_isequal(ax.XAxisLocation, 'origin');
ax.YAxisLocation = 'origin';
assert_isequal(ax.YAxisLocation, 'origin');
after = getframe(f);
assert_isfalse(isequal(before.cdata, after.cdata));
% the X ruler line runs through y = 0: a dark row at 1/3 of the plot box height
img = double(after.cdata);
dark = all(img < 100, 3);
pos = ax.InnerPosition;
fh = size(img, 1);
fw = size(img, 2);
rowOfZero = round(fh - (pos(2) + pos(4) / 3) * fh);
rows = max(1, rowOfZero - 2):min(fh, rowOfZero + 2);
cols = round((pos(1) + 0.2 * pos(3)) * fw):round((pos(1) + 0.8 * pos(3)) * fw);
assert_istrue(any(sum(dark(rows, cols), 2) > 0.9 * numel(cols)));
% the Y ruler line runs through x = 0: a dark column at the middle
colOfZero = round((pos(1) + pos(3) / 2) * fw);
cols = max(1, colOfZero - 2):min(fw, colOfZero + 2);
rows = round(fh - (pos(2) + 0.8 * pos(4)) * fh):round(fh - (pos(2) + 0.2 * pos(4)) * fh);
assert_istrue(any(sum(dark(rows, cols), 1) > 0.9 * numel(rows)));
% back to the box edges
ax.XAxisLocation = 'bottom';
ax.YAxisLocation = 'left';
assert_isequal(getframe(f).cdata, before.cdata);
delete(f);
%=============================================================================
% Layer keeps only top / bottom
f = figure('Visible', 'off');
ax = axes(f);
assert_istrue(setFails(ax, 'Layer', 'origin'));
delete(f);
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
