%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Expected triangles come from the reference; rows and vertices are compared in sorted order.
canonical = @(T) sortrows(sort(T, 2));
%=============================================================================
% a grid square is split by the diagonal from (x, y + 1) to (x + 1, y)
T = delaunay([0 1 0 1], [0 0 1 1]);
asserts.isequal(canonical(T), [1 2 3; 2 3 4]);
asserts.isequal(canonical(delaunayn([0 0; 1 0; 0 1; 1 1])), [1 2 3; 2 3 4]);
DT = delaunayTriangulation([0 0; 1 0; 0 1; 1 1]);
asserts.isequal(canonical(DT.ConnectivityList), [1 2 3; 2 3 4]);
%=============================================================================
% the result does not depend on the order of the points
P = [0 0; 1 0; 0 1; 1 1];
ps = perms(1:4);
for k = 1:size(ps, 1)
  Q = P(ps(k, :), :);
  T = delaunay(Q(:, 1), Q(:, 2));
  p = ps(k, :);
  asserts.isequal(canonical(p(T)), [1 2 3; 2 3 4]);
end
%=============================================================================
% cocircular points are split in lexicographic order of x, then y
T = delaunay([1 0 -1 0], [0 1 0 -1]);
asserts.isequal(canonical(T), [1 2 4; 2 3 4]);
c5 = [5 0; 4 3; 3 4; 0 5; -3 4; -4 3; -5 0; -4 -3; -3 -4; 0 -5; 3 -4; 4 -3];
T = delaunay(c5(:, 1), c5(:, 2));
asserts.isequal(canonical(T), [1 2 12; 2 3 12; 3 4 11; 3 11 12; 4 5 10; 4 10 11; 5 6 9; 5 9 10; 6 7 8; 6 8 9]);
T = delaunay([c5(:, 1); 0], [c5(:, 2); 0]);
asserts.isequal(size(T, 1), 12);
asserts.istrue(all(any(T == 13, 2)));
%=============================================================================
[X, Y] = meshgrid(0:2, 0:2);
T = delaunay(X(:), Y(:));
asserts.isequal(canonical(T), [1 2 4; 2 3 5; 2 4 5; 3 5 6; 4 5 7; 5 6 8; 5 7 8; 6 8 9]);
[X, Y] = meshgrid(3:-1:0, 0:2);
T = delaunay(X(:), Y(:));
expected = [1 2 5; 1 4 5; 2 3 6; 2 5 6; 4 5 8; 4 7 8; 5 6 9; 5 8 9; 7 8 11; 7 10 11; 8 9 12; 8 11 12];
asserts.isequal(canonical(T), expected);
[X, Y] = meshgrid((0:4) + 1e6, (0:3) - 7);
T = delaunay(X(:), Y(:));
expected = [1 2 5; 2 3 6; 2 5 6; 3 4 7; 3 6 7; 4 7 8; 5 6 9; 6 7 10; 6 9 10; 7 8 11; 7 10 11; 8 11 12; ...
  9 10 13; 10 11 14; 10 13 14; 11 12 15; 11 14 15; 12 15 16; 13 14 17; 14 15 18; 14 17 18; 15 16 19; ...
  15 18 19; 16 19 20];
asserts.isequal(canonical(T), expected);
[X, Y] = meshgrid(0:0.1:0.4, 0:0.1:0.3);
T = delaunay(X(:), Y(:));
asserts.isequal(canonical(T), expected);
%=============================================================================
% rotated grids: exact predicates decide on the rounded coordinates
[X, Y] = meshgrid(0:2, 0:2);
T = delaunay(X(:) - Y(:), X(:) + Y(:));
asserts.isequal(canonical(T), [1 2 5; 1 4 5; 2 3 6; 2 5 6; 4 5 8; 4 7 8; 5 6 9; 5 8 9]);
R = [0 0; -0.49999999999999994 0.86602540378443871; -0.99999999999999989 1.7320508075688774; ...
  0.86602540378443871 0.49999999999999994; 0.36602540378443876 1.3660254037844386; ...
  -0.13397459621556118 2.2320508075688772; 1.7320508075688774 0.99999999999999989; ...
  1.2320508075688774 1.8660254037844386; 0.73205080756887753 2.7320508075688772];
T = delaunay(R(:, 1), R(:, 2));
asserts.isequal(canonical(T), [1 2 5; 1 4 5; 2 3 6; 2 5 6; 3 6 9; 4 5 7; 5 6 8; 5 7 8; 6 8 9; 7 8 9]);
%=============================================================================
% data far from the origin or with very different axis scales
rng(3);
P = rand(1000, 2) + [1e7, -3e5];
T = delaunay(P(:, 1), P(:, 2));
asserts.isequal(size(T), [1980, 3]);
asserts.isequal(numel(unique(T)), 1000);
rng(3);
x = rand(1000, 1);
y = rand(1000, 1);
T = delaunay(x * 1e6, y * 1e-3);
asserts.isequal(size(T), [1980, 3]);
asserts.isequal(canonical(delaunayn([x * 1e6, y * 1e-3])), canonical(T));
for offset = [1e5, 1e6, 1e8]
  T = delaunay(x + offset, y - offset / 3);
  asserts.isequal(size(T, 1), 1980);
end
%=============================================================================
% triangles are counterclockwise and tetrahedra have a positive volume
rng(7);
P = rand(30, 2);
T = delaunay(P(:, 1), P(:, 2));
A = P(T(:, 2), :) - P(T(:, 1), :);
B = P(T(:, 3), :) - P(T(:, 1), :);
asserts.istrue(all(A(:, 1) .* B(:, 2) - A(:, 2) .* B(:, 1) > 0));
P = rand(30, 3);
T = delaunay(P(:, 1), P(:, 2), P(:, 3));
volumes = zeros(size(T, 1), 1);
for k = 1:size(T, 1)
  volumes(k) = det(P(T(k, 2:4), :) - P(T(k, 1), :));
end
asserts.istrue(all(volumes > 0));
%=============================================================================
% duplicate points are triangulated once, through their first index
D = [0 0; 1 0; 0 1; 1 1; 1 0; 0.5 0.2];
T = delaunay(D(:, 1), D(:, 2));
asserts.isequal(canonical(T), [1 2 6; 1 3 6; 2 4 6; 3 4 6]);
N = [0 0; 1 0; 0 1; 1 1; 1e-17 0; 0.5 0.5 + 1e-16];
T = delaunay(N(:, 1), N(:, 2));
asserts.isequal(canonical(T), [1 3 6; 1 5 6; 2 4 6; 2 5 6; 3 4 6]);
%=============================================================================
% cospherical points in 3-D
[X, Y, Z] = ndgrid(0:1, 0:1, 0:1);
C = [X(:) Y(:) Z(:)];
cube = [1 2 3 5; 2 3 4 7; 2 3 5 7; 2 4 6 7; 2 5 6 7; 4 6 7 8];
asserts.isequal(canonical(delaunay(C(:, 1), C(:, 2), C(:, 3))), cube);
asserts.isequal(canonical(delaunayn(C)), cube);
asserts.isequal(canonical(delaunay(C(:, 1) * 2 + 5, C(:, 2) * 0.5, C(:, 3) - 3)), cube);
DT = delaunayTriangulation(C);
asserts.isequal(canonical(DT.ConnectivityList), cube);
ps = [7 2 5 4 1 3 8 6; 2 1 4 6 3 8 5 7; 5 1 6 8 4 2 7 3];
for k = 1:size(ps, 1)
  Q = C(ps(k, :), :);
  T = delaunay(Q(:, 1), Q(:, 2), Q(:, 3));
  p = ps(k, :);
  asserts.isequal(canonical(p(T)), cube);
end
T = delaunay(C(:, 3), C(:, 2), C(:, 1));
asserts.isequal(canonical(T), [1 2 3 5; 2 3 4 5; 2 4 5 6; 3 4 5 7; 4 5 6 7; 4 6 7 8]);
[X, Y, Z] = meshgrid(0:1, 0:1, 0:1);
T = delaunay(X(:), Y(:), Z(:));
asserts.isequal(canonical(T), [1 2 3 5; 2 3 4 6; 2 3 5 6; 3 4 6 7; 3 5 6 7; 4 6 7 8]);
O = [1 0 0; -1 0 0; 0 1 0; 0 -1 0; 0 0 1; 0 0 -1];
T = delaunay(O(:, 1), O(:, 2), O(:, 3));
asserts.isequal(canonical(T), [1 3 5 6; 1 4 5 6; 2 3 5 6; 2 4 5 6]);
[X, Y, Z] = ndgrid(0:2, 0:1, 0:1);
T = delaunay(X(:), Y(:), Z(:));
expected = [1 2 4 7; 2 3 5 8; 2 4 5 10; 2 4 7 10; 2 5 8 10; 2 7 8 10; 3 5 6 11; 3 5 8 11; ...
  3 6 9 11; 3 8 9 11; 5 8 10 11; 6 9 11 12];
asserts.isequal(canonical(T), expected);
%=============================================================================
% collinear or coplanar points have no triangulation
asserts.checkerror('delaunay([1 2 3 4], [2 4 6 8])', ...
  _('Error computing the Delaunay triangulation. The points may be collinear.'));
asserts.checkerror('delaunay([0 1 0 1], [0 0 1 1], [0 0 0 0])', ...
  _('Error computing the Delaunay triangulation. The points may be collinear.'));
asserts.checkerror('delaunay([0 1 1 0], [0 1 1 0])', ...
  _('Error computing the Delaunay triangulation. The points may be collinear.'));
%=============================================================================
