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
% contourc gives its open lines first, in the order their ends meet a scan of the
% horizontal edges then of the vertical ones. It then scans the columns from both sides
% inward (first, last, second, ...): a closed line starts at its top crossing of the
% first column reached and heads inward. Every expected value was measured.
%=============================================================================
function starts = line_starts(M)
  starts = zeros(2, 0);
  col = 1;
  while col < size(M, 2)
    n = M(2, col);
    starts(:, end + 1) = M(:, col + 1);
    col = col + n + 1;
  end
end
%=============================================================================
starts = line_starts(contourc(magic(8), [30 30]));
expected = [1.44 1.548 3.537 5.556 7.532 1 8 8 2 2 7 4 4; ...
  8 1 8 1 8 3.565 5.217 3.667 7.349 4.5 7.377 5.067 3.588];
asserts.isapprox(starts, expected, 0, 1e-3);
%=============================================================================
% two bumps: the one whose column is nearer a side of the grid comes first
[X, Y] = meshgrid(1:12, 1:12);
bump = @(cx, cy) exp(-((X - cx - 0.3) .^ 2 + (Y - cy - 0.2) .^ 2) / 2);
starts = line_starts(contourc(bump(4, 4) + bump(9, 9), [0.5 0.5]));
asserts.isapprox(starts, [10 4; 10.17 5.385], 0, 1e-2);
starts = line_starts(contourc(bump(4, 4) + bump(4, 9), [0.5 0.5]));
asserts.isapprox(starts, [4 4; 10.38 5.389], 0, 1e-2);
%=============================================================================
% The lines on the holes of the grid come in the order the holes are found: the NaN points
% column by column, each from the top, and around each the edges of its cells clockwise from
% the top left. The same two lines come in the other order around one NaN and a column of
% two.
[X, Y] = meshgrid(1:11, 1:11);
Z = 0.13 * (X - 6.03) + (Y - 5.07);
Z(5, 6) = NaN;
starts = line_starts(contourc(Z, [0 0]));
asserts.isapprox(starts, [7 5; 4.944 5.204], 0, 1e-3);
Z(6, 6) = NaN;
starts = line_starts(contourc(Z, [0 0]));
asserts.isapprox(starts, [5 7; 5.204 4.944], 0, 1e-3);
%=============================================================================
% the way round follows the column the line starts from
M = contourc(bump(4, 4), [0.5 0.5]);
asserts.istrue(M(1, 3) > M(1, 2));
M = contourc(bump(9, 9), [0.5 0.5]);
asserts.istrue(M(1, 3) < M(1, 2));
