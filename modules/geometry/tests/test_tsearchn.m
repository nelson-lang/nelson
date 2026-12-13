%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
p = [0 0; 1 0; 1 1; 0 1];
t = delaunayn(p);
q = [0.25 0.25; 2 2];
[idx, bary] = tsearchn(p, t, q);
asserts.istrue(~isnan(idx(1)));
asserts.istrue(isnan(idx(2)));
asserts.isapprox(sum(bary(1, :)), 1, 1e-12);
%=============================================================================
% many queries get the same simplex and coordinates as one query at a time
[gx, gy] = meshgrid(0:3);
p = [gx(:), gy(:)];
t = delaunayn(p);
[qx, qy] = meshgrid(-0.5:0.25:3.5);
q = [qx(:), qy(:); NaN, 1; 1, NaN];
[idx, bary] = tsearchn(p, t, q);
asserts.isequal(size(idx), [size(q, 1), 1]);
asserts.isequal(size(bary), [size(q, 1), 3]);
for k = 1:size(q, 1)
  [i1, b1] = tsearchn(p, t, q(k, :));
  asserts.istrue(isequaln(idx(k), i1));
  asserts.istrue(isequaln(bary(k, :), b1));
end
inside = ~isnan(idx);
asserts.isequal(nnz(inside), nnz(all(q >= 0 & q <= 3, 2)));
for k = find(inside)'
  asserts.isapprox(bary(k, :) * p(t(idx(k), :), :), q(k, :), 1e-12);
end
%=============================================================================
% a barycentric coordinate down to -1e4*eps per vertex still counts as inside
p = [0 0; 1 0; 0 1];
T = 3e4 * eps;
q = [-0.9 * T, 0.5; -1.1 * T, 0.5; -0.9 * T, -0.9 * T; 1 + 0.9 * T, -0.9 * T; -0.6 * T, -1.2 * T];
[idx, bary] = tsearchn(p, [1 2 3], q);
asserts.istrue(isequaln(idx, [1; NaN; 1; 1; NaN]));
asserts.isapprox(bary(1, :), [0.5 + 0.9 * T, -0.9 * T, 0.5], 1e-15);
p3 = [0 0 0; 1 0 0; 0 1 0; 0 0 1];
T = 4e4 * eps;
idx = tsearchn(p3, [1 2 3 4], [-0.9 * T, 0.2, 0.2; -1.1 * T, 0.2, 0.2]);
asserts.istrue(isequaln(idx, [1; NaN]));
% the tolerance does not depend on the scale or the position of the points
T = 3e4 * eps;
idx = tsearchn(p * 1e6 + 5, [1 2 3], [5 - 0.9 * T * 1e6, 5 + 0.5e6; 5 - 1.1 * T * 1e6, 5 + 0.5e6]);
asserts.istrue(isequaln(idx, [1; NaN]));
%=============================================================================
% a point on a shared edge or vertex gets the last simplex that contains it
ang = (0:5)' * pi / 3;
p = [0 0; cos(ang), sin(ang)];
t = [1 2 3; 1 3 4; 1 4 5; 1 5 6; 1 6 7; 1 7 2];
q = [0 0; p(2:7, :) / 2];
asserts.isequal(tsearchn(p, t, q)', [6 6 2 3 4 5 6]);
asserts.isequal(tsearchn(p, t([3 6 1 5 2 4], :), q)', [6 3 5 5 6 6 4]);
asserts.isequal(tsearchn(p, t, [0 0]), 6);
%=============================================================================
% a large set of queries, searched on a grid of cells, gets the same simplices and
% coordinates as one query at a time, in 2-D with clustered points and in 3-D
rng(5);
p = [rand(60, 2); 0.5 + 1e-4 * rand(60, 2)];
t = delaunayn(p);
q = [rand(150, 2) * 1.2 - 0.1; 0.5 + 1e-4 * rand(150, 2); p(1:20, :); Inf, 0.5; NaN, 0.5];
[idx, bary] = tsearchn(p, t, q);
for k = 1:size(q, 1)
  [i1, b1] = tsearchn(p, t, q(k, :));
  asserts.istrue(isequaln(idx(k), i1));
  asserts.istrue(isequaln(bary(k, :), b1));
end
p3 = rand(40, 3);
t3 = delaunayn(p3);
q3 = [rand(200, 3) * 1.2 - 0.1; p3(1:10, :)];
[idx, bary] = tsearchn(p3, t3, q3);
for k = 1:size(q3, 1)
  [i1, b1] = tsearchn(p3, t3, q3(k, :));
  asserts.istrue(isequaln(idx(k), i1));
  asserts.istrue(isequaln(bary(k, :), b1));
end
inside = ~isnan(idx);
asserts.istrue(nnz(inside) > 50);
for k = find(inside)'
  asserts.isapprox(bary(k, :) * p3(t3(idx(k), :), :), q3(k, :), 1e-12);
end
%=============================================================================
% one simplex and more queries than the grid search threshold
q = [0.2 0.2; 0.1 0.3; 2 2; 0.5 0.5; 0 0; 0.3 0.3; 0.1 0.1; 0.2 0.1; 0.4 0.4];
idx = tsearchn([0 0; 1 0; 0 1], [1 2 3], q);
asserts.istrue(isequaln(idx', [1 1 NaN 1 1 1 1 1 1]));
%=============================================================================
