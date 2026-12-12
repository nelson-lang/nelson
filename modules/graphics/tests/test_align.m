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
P = [20 30 60 20; 100 80 40 30; 50 150 80 25];
% positions as a matrix: the rows come back aligned
asserts.isequal(align(P, 'Left', 'None'), [20 30 60 20; 20 80 40 30; 20 150 80 25]);
asserts.isequal(align(P, 'Center', 'None'), [50 30 60 20; 60 80 40 30; 40 150 80 25]);
asserts.isequal(align(P, 'Right', 'None'), [80 30 60 20; 100 80 40 30; 60 150 80 25]);
asserts.isequal(align(P, 'Distribute', 'None'), P);
asserts.isequal(align(P, 'None', 'Top'), [20 155 60 20; 100 145 40 30; 50 150 80 25]);
asserts.isequal(align(P, 'None', 'Middle'), [20 92.5 60 20; 100 87.5 40 30; 50 90 80 25]);
asserts.isequal(align(P, 'None', 'Bottom'), [20 30 60 20; 100 30 40 30; 50 30 80 25]);
asserts.isequal(align(P, 'None', 'Distribute'), [20 30 60 20; 100 85 40 30; 50 150 80 25]);
asserts.isequal(align(P, 'center', 'middle'), [50 92.5 60 20; 60 87.5 40 30; 40 90 80 25]);
% a fixed distance is given in points
asserts.isapprox(align(P, 'Fixed', 7, 'None'), [20 30 60 20; 178 + 2 / 3 80 40 30; 89 + 1 / 3 150 80 25], 1e-10);
asserts.isequal(align(P, 'None', 'Fixed', 9), [20 30 60 20; 100 62 40 30; 50 104 80 25]);
asserts.isapprox(align(P, 'Left', 'Fixed', 5), [20 30 60 20; 20 56 + 2 / 3 40 30; 20 93 + 1 / 3 80 25], 1e-10);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = gobjects(1, 3);
for k = 1:3
  h(k) = uicontrol(f, 'Style', 'pushbutton', 'Position', P(k, :));
end
% with an output, the objects do not move
pos = align(h, 'Left', 'Top');
asserts.isequal(pos, [20 155 60 20; 20 145 40 30; 20 150 80 25]);
asserts.isequal(cell2mat(get(h, 'Position')), P);
align(h, 'Left', 'Top');
asserts.isequal(cell2mat(get(h, 'Position')), pos);
% axes and controls together, in pixels
ax = axes(f, 'Units', 'pixels', 'Position', [300 200 100 100]);
h(1).Position = P(1, :);
align([h(1), ax], 'Right', 'None');
asserts.isequal(h(1).Position, [340 30 60 20]);
asserts.isequal(ax.Position, [300 200 100 100]);
% other units are kept
set(h, 'Units', 'normalized');
align(h, 'Left', 'None');
asserts.isequal(get(h, 'Units'), {'normalized'; 'normalized'; 'normalized'});
left = cellfun(@(p) p(1), get(h, 'Position'));
asserts.isapprox(left, repmat(19 / 560, 3, 1), 1e-10);
close(f);
%=============================================================================
msg = 'Wrong number of input arguments.';
assert_checkerror('align(P)', msg, 'Nelson:align:wrongNumberInputs');
assert_checkerror('align(P, ''Left'')', msg, 'Nelson:align:wrongNumberInputs');
msg = 'Invalid alignment option: Sideways.';
assert_checkerror('align(P, ''Sideways'', ''None'')', msg, 'Nelson:align:invalidOption');
msg = 'A fixed alignment needs a distance in points.';
assert_checkerror('align(P, ''Fixed'', ''None'', ''None'')', msg, 'Nelson:align:invalidDistance');
msg = 'Positions must be a matrix of four columns.';
assert_checkerror('align([1 2 3], ''Left'', ''None'')', msg, 'Nelson:align:invalidPositions');
%=============================================================================
