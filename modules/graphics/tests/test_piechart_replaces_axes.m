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
% Without a Parent, piechart and donutchart take the place of the current axes: the
% axes is deleted, the chart keeps its Position and becomes the current axes.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 480 360], 'Color', 'w');
ax = subplot(1, 2, 1);
inner = ax.InnerPosition;
p = piechart([1 2 3]);
assert_isfalse(isvalid(ax));
assert_isequal(p.Parent, f);
assert_isapprox(p.InnerPosition, inner, 1e-10);
assert_isequal(p.PositionConstraint, 'innerposition');
assert_isequal(f.CurrentAxes, p);
%=============================================================================
% a held axes cannot receive a chart
ax2 = subplot(1, 2, 2);
hold on;
plot(1:3);
msg = 'Adding a donutchart to an axes is not supported. Turn hold off.';
assert_checkerror('donutchart([1 2 3])', msg, 'Nelson:graphics:chartOnHeldAxes');
assert_istrue(isvalid(ax2));
hold off;
d = donutchart([1 2 3]);
assert_isfalse(isvalid(ax2));
assert_isequal(numel(f.Children), 2);
%=============================================================================
% subplot on the cell of a chart selects the chart
assert_isequal(subplot(1, 2, 1), p);
assert_isequal(f.CurrentAxes, p);
close(f);
%=============================================================================
% the place of an axes given by Position
f = figure('Visible', 'off');
ax = axes('Position', [0.1 0.2 0.3 0.4]);
p = piechart([1 2]);
assert_isfalse(isvalid(ax));
assert_isapprox(p.Position, [0.1 0.2 0.3 0.4], 1e-10);
close(f);
%=============================================================================
% the wedges are drawn in the cell of the chart: top left, not bottom left
f = figure('Visible', 'off', 'Position', [100 100 480 360], 'Color', 'w');
subplot(2, 2, 1);
piechart([1 2 3], 'Labels', {'', '', ''});
img = getframe(f).cdata;
[h, w, ~] = size(img);
colored = max(img, [], 3) - min(img, [], 3) > 60;
assert_istrue(nnz(colored(1:round(h / 2), 1:round(w / 2))) > 1000);
assert_isequal(nnz(colored(round(h / 2):end, :)), 0);
close(f);
%=============================================================================
