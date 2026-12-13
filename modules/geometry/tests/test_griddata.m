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
vq = griddata(p(:, 1), p(:, 2), p(:, 1) + p(:, 2), 0.25, 0.25);
asserts.isapprox(vq, 0.5, 1e-12);
[xq, yq, vq] = griddata(p(:, 1), p(:, 2), p(:, 1) + p(:, 2), 0.25, 0.25);
asserts.isapprox([xq, yq, vq], [0.25, 0.25, 0.5], 1e-12);
%=============================================================================
% a plane is rebuilt inside the convex hull, NaN outside
[gx, gy] = meshgrid(linspace(0, 1, 7));
x = [0; 1; 0; 1; 0.3; 0.6; 0.8; 0.2; 0.5];
y = [0; 0; 1; 1; 0.4; 0.7; 0.1; 0.9; 0.5];
v = 2 * x - 3 * y + 1;
vq = griddata(x, y, v, gx, gy);
asserts.isequal(size(vq), size(gx));
asserts.isapprox(vq, 2 * gx - 3 * gy + 1, 1e-12);
vq = griddata(x, y, v, [0.5, 1.5], [0.5, 0.5]);
asserts.isapprox(vq(1), 0.5, 1e-12);
asserts.istrue(isnan(vq(2)));
% 'nearest' also gives a value outside the convex hull
vq = griddata(x, y, v, [0.52, 0.79, 1.5], [0.49, 0.12, 0.9], 'nearest');
asserts.isapprox(vq, [0.5, 2.3, 0], 1e-12);
%=============================================================================
% 'nearest' keeps the last of several equally near points, a NaN query gives NaN
p = [0 0; 2 0; 0 2; 2 2; 1 1];
vq = griddata(p(:, 1), p(:, 2), (1:5)', [1, 3, 1.5, NaN, 0.1], [0, 3, 0.5, 1, 0.1], 'nearest');
asserts.isequal(isnan(vq), [false, false, false, true, false]);
asserts.isequal(vq([1, 2, 3, 5]), [5, 4, 5, 1]);
% an empty query or collinear points give an empty result
vq = griddata(p(:, 1), p(:, 2), (1:5)', zeros(1, 0), zeros(1, 0));
asserts.isequal(size(vq), [0, 0]);
lastwarn('');
vq = griddata([0; 1; 2; 3], [0; 1; 2; 3], (1:4)', [1.4, 5], [1.4, 5], 'nearest');
asserts.isequal(size(vq), [0, 0]);
asserts.isequal(lastwarn(), _('The underlying triangulation is empty - the points may be collinear.'));
%=============================================================================
% 'v4' is a biharmonic spline through the data points, also outside their convex hull
x = [0; 1; 0; 1; 0.3; 0.6; 0.8; 0.2; 0.5];
y = [0; 0; 1; 1; 0.7; 0.2; 0.55; 0.35; 0.95];
z = [1; 2; -1; 0.5; 3; 0.25; -2; 1.5; 0.75];
xq = [0.1, 0.45, 0.9, -0.5, 1.7, 0.3];
yq = [0.2, 0.5, 0.15, 0.4, 2, 0.7];
ref = [1.154053804256252, 1.2368391571902495, 0.68411795957362109, ...
       0.71865536086348314, 1.2960470884852819, 3.0000000000000062];
vq = griddata(x, y, z, xq, yq, 'v4');
asserts.isequal(class(vq), 'double');
asserts.isequal(size(vq), [1, 6]);
asserts.isapprox(vq, ref, 1e-12);
asserts.isapprox(griddata(x, y, z, xq, yq, "V4"), ref, 1e-12);
% the coordinates are not normalized: the spline depends on their scale
vq = griddata(x * 1000, y * 1000, z, xq * 1000, yq * 1000, 'v4');
asserts.isapprox(vq, [1.1448915444704824, 1.2232716850334482, 0.47010290168111624, ...
                      -1.2775050899203535, 1.2438064990846129, 3.0000000000000027], 1e-11);
% NaN or infinite queries and NaN data values give NaN
vq = griddata(x, y, z, [NaN, 0.3, 0, 1, 0.6, Inf], [0.5, 0.7, 0, 1, NaN, 0.4], 'v4');
asserts.isequal(isnan(vq), [true, false, false, false, true, true]);
asserts.isapprox(vq(2:4), [3, 1, 0.5], 1e-12);
asserts.istrue(all(isnan(griddata(x, y, [z(1:8); NaN], xq, yq, 'v4'))));
%=============================================================================
% 'v4' merges the points closer on both axes than eps(range / 2)^(1/3), at their
% mean position with the mean of their values
lastwarn('');
vq = griddata([x; 0.3], [y; 0.7], [z; 5], xq, yq, 'v4');
[~, id] = lastwarn();
asserts.isequal(id, 'Nelson:griddata:duplicateDataPoints');
asserts.isapprox(vq, [1.0678071463635126, 1.690832473242756, 0.67949529011072229, ...
                      0.73681569875953112, 1.3121204394943904, 4.0000000000000036], 1e-12);
vq = griddata([x; 0.3 + 2e-6], [y; 0.7 - 1e-6], [z; 5], xq, yq, 'v4');
asserts.isapprox(vq, [1.0678062679001084, 1.690840206849197, 0.67949427277695129, ...
                      0.73681296876957969, 1.3121224974137817, 4.0000008477456372], 1e-10);
% in (y, x) order, the first point not yet merged takes the next ones close to it
vq = griddata([x; 0.3 + 1e-6; 0.3 + 2e-6], [y; 0.7 + 4e-6; 0.7 + 2e-6], [z; 5; 7], xq, yq, 'v4');
asserts.isapprox(vq(6), 5.0000069327354737, 1e-10);
vq = griddata([x; 0.3 + 3e-6; 0.3 + 6e-6], [y; 0.7; 0.7], [z; 5; 7], xq, yq, 'v4');
asserts.isapprox(vq(6), 3.0807480835701426, 1e-6);
lastwarn('');
griddata([x; 0.3 + 4.9e-6], [y; 0.7], [z; 5], xq, yq, 'v4');
asserts.isequal(lastwarn(), '');
%=============================================================================
% 'v4' accepts collinear points, one point, complex values and single queries
vq = griddata([0, 1, 2, 3], [0, 1, 2, 3], [1, 2, 0, 4], [0.5, 1.5, 5], [0.5, 1, 0], 'v4');
asserts.isapprox(vq, [2.4095242449031087, 1.5619880486443734, -3.0729287350911103], 1e-12);
asserts.isequal(griddata(0.5, 0.5, 2, [0.5, 2], [0.5, 0], 'v4'), [NaN, -Inf]);
asserts.isapprox(griddata([0, 1], [0, 1], [1, 3], [0.5, 2], [0.5, 0], 'v4'), ...
                 [2.0607884380690047, 3.8176346857929859], 1e-12);
vq = griddata(x, y, z + 1i * x, xq, yq, 'v4');
asserts.isapprox(vq, ref + 1i * [0.080379070392838203, 0.45342310536204555, 0.92000536229605001, ...
                                 0.09405933892313835, 0.12615370884677693, 0.3], 1e-12);
vq = griddata(x, y, z, single(xq), yq, 'v4');
asserts.isequal(class(vq), 'double');
asserts.isapprox(vq, ref, 1e-5);
asserts.isequal(size(griddata(x, y, z, [], [], 'v4')), [0, 0]);
%=============================================================================
% a row vector and a column vector of queries describe a grid, for every method
[xg, yg, vq] = griddata(x, y, z, [0.1, 0.5, 0.9], [0.2; 0.8], 'v4');
[XG, YG] = meshgrid([0.1, 0.5, 0.9], [0.2; 0.8]);
asserts.isequal(xg, XG);
asserts.isequal(yg, YG);
asserts.isapprox(vq, [1.154053804256252, 0.53827267661431755, 0.25313127368931099; ...
                      1.325800501747151, 1.2150584640902142, -0.79710902994848176], 1e-12);
asserts.isequal(size(griddata(x, y, z, [0.1; 0.5; 0.9], [0.2, 0.8])), [2, 3]);
asserts.isequal(size(griddata(x, y, z, 0.4, [0.1, 0.5, 0.9], 'nearest')), [3, 1]);
asserts.isequal(size(griddata(x, y, z, [0.1; 0.5; 0.9], 0.4, 'v4')), [1, 3]);
% x and y vectors matching the columns and rows of V describe a grid of samples
gx = [0, 0.5, 1];
gy = [0; 0.4; 1.2; 2];
GZ = [1, 2, 3; 0, -1, 2; 4, 1, 0; 2, 2, 1];
asserts.isapprox(griddata(gx, gy, GZ, [0.2, 0.7], [0.3, 1.5], 'v4'), ...
                 [-0.13645431590926194, 0.25132304949605122], 1e-12);
asserts.isapprox(griddata(gx, gy, GZ, [0.2, 0.7], [0.3, 1.5]), [0.35, 0.975], 1e-12);
%=============================================================================
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], [0 1], [0 1 2])', ...
                   _('Query coordinates must have the same size, or be a row vector and a column vector.'), ...
                   'Nelson:griddata:querySizeMismatch');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], ones(1, 1, 2), ones(1, 1, 2))', ...
                   _('Query coordinates must be vectors or matrices.'), 'Nelson:griddata:queryHigherDimensions');
asserts.checkerror('griddata([0 1 0], [0 0], [1 2 3], 0.2, 0.2)', ...
                   _('X and Y must have as many elements as V, or be vectors matching the columns and rows of V.'), ...
                   'Nelson:griddata:dataSizeMismatch');
asserts.checkerror('griddata([0 1 0] + 1i, [0 0 1], [1 2 3], 0.2, 0.2)', ...
                   _('Point coordinates must be real.'), 'Nelson:griddata:complexCoordinates');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], 0.2 + 1i, 0.2, ''nearest'')', ...
                   _('Point coordinates must be real.'), 'Nelson:griddata:complexCoordinates');
asserts.checkerror('griddata([0 1 0 0], [0 0 1 0], [0 0 0 1], [1 2 3 4], 0.2, 0.2, [0.2 0.2])', ...
                   _('Query coordinates must have the same size.'), 'Nelson:griddata:querySizeMismatch3D');
asserts.checkerror('griddata([0 1 0 0], [0 0 1 0], [0 0 0 1], [1 2 3 4], 0.2, 0.2, 0.2, ''v4'')', ...
  sprintf(_('The ''%s'' method only supports two-dimensional data.'), 'v4'), 'Nelson:griddata:twoDimensional');
asserts.checkerror('griddata(single([0 1 0]), [0 0 1], [1 2 3], 0.2, 0.2, ''v4'')', ...
  sprintf(_('The ''%s'' method requires double data points and values.'), 'v4'), 'Nelson:griddata:doubleData');
asserts.checkerror('griddata([0 1 0], [0 0 1], [true false true], 0.2, 0.2, ''v4'')', ...
  sprintf(_('The ''%s'' method requires double data points and values.'), 'v4'), 'Nelson:griddata:doubleData');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], int32(1), 0, ''v4'')', ...
                   _('The ''v4'' method requires double or single query coordinates.'), 'Nelson:griddata:v4QueryType');
asserts.checkerror('griddata([], [], [], 0.2, 0.2, ''v4'')', ...
                   _('The ''v4'' method requires at least one data point.'), 'Nelson:griddata:v4NoData');
asserts.checkerror('griddata([0 1 Inf], [0 0 1], [1 2 3], 0.2, 0.2, ''v4'')', ...
  sprintf(_('The ''%s'' method requires finite data coordinates.'), 'v4'), 'Nelson:griddata:infiniteCoordinates');
asserts.checkerror('griddata([0 0; 1 0; 0 1], [1 2], 0.2, 0.2, ''v4'')', ...
                   _('The number of data points and values must match.'), 'Nelson:griddata:pointsValuesMismatch');
%=============================================================================
% the 'linear' and 'nearest' methods average the values of identical points
x = [0; 1; 0; 1; 0.3; 0.6; 0.8; 0.2; 0.5];
y = [0; 0; 1; 1; 0.7; 0.2; 0.55; 0.35; 0.95];
z = [1; 2; -1; 0.5; 3; 0.25; -2; 1.5; 0.75];
lastwarn('');
vq = griddata([x; 0.3], [y; 0.7], [z; 5], [0.3 0.31], [0.7 0.7], 'linear');
asserts.isequal(lastwarn(), _('Duplicate data points have been merged and their values averaged.'));
asserts.isapprox(vq, [4, 3.8717741935483874], 1e-13);
vq = griddata([0; 1; 0; 1; 0; 1], [0; 0; 1; 1; 0; 0], [1; 2; 3; 4; 7; 9], [0 1 0.5], [0 0 0], 'nearest');
asserts.isequal(vq, [4, 5.5, 5.5]);
asserts.checkerror('griddata([0; 1; 0; 1; NaN], [0; 0; 1; 1; 0.7], (1:5).'', 0.5, 0.5)', ...
  _('Data point coordinates must be finite.'), 'Nelson:scatteredInterpolant:nonFiniteCoordinates');
%=============================================================================
% the griddata method name is not case sensitive
x = [0; 1; 0; 1; 0.4];
y = [0; 0; 1; 1; 0.6];
v = [1; 2; 3; 4; 5];
asserts.isapprox(griddata(x, y, v, 0.3, 0.2, 'LINEAR'), 2.5, 1e-12);
asserts.isequal(griddata(x, y, v, 0.3, 0.2, "Nearest"), 1);
asserts.isapprox(griddata(x, y, v, 0.3, 0.2, 'Cubic'), 2.9764786324786323, 1e-14);
asserts.isapprox(griddata(x, y, v, 0.3, 0.2, 'V4'), 2.7825104713650459, 1e-12);
asserts.checkerror('griddata([0; 1; 0], [0; 0; 1], [1; 2; 3], 0.2, 0.2, ''spline'')', ...
  _('Method must be ''linear'', ''nearest'', ''natural'', ''cubic'' or ''v4''.'), 'Nelson:griddata:invalidMethod');
%=============================================================================
% 'natural' is Sibson natural neighbor interpolation (values from the reference)
x = [0; 1; 0; 1; 0.4];
y = [0; 0; 1; 1; 0.6];
v = (1:5)';
z = griddata(x, y, v, [0.3 0.7], [0.2; 0.9], 'natural');
asserts.isapprox(z, [2.4989911727616647, 2.7727916758910776; 3.7000000000000002, 4.0647058823529409], 1e-14);
%=============================================================================
% 'cubic' joins one cubic patch per Delaunay triangle with continuous gradients
% (values from the reference)
x = [0; 1; 0; 1; 0.4];
y = [0; 0; 1; 1; 0.6];
v = (1:5)';
z = griddata(x, y, v, [0.3 0.7], [0.2; 0.9], 'cubic');
asserts.isapprox(z, [2.9764786324786323, 3.2817261158594491; 4.2585523504273501, 4.5563468325791856], 1e-14);
z = griddata(x, y, v, [0 1 0.4 1 0.5], [0 0 0.6 1 0], 'cubic');
asserts.isequal(z(1:4), [1 2 5 4]);
asserts.isapprox(z(5), 2.0499999999999998, 1e-15);
z = griddata(x, y, v + 1i * v .^ 2, 0.3, 0.2, 'cubic');
asserts.isapprox(z, 2.9764786324786323 + 12.873931623931622i, 1e-14);
z = griddata([0; 3; 0; 3; 1], [0; 0; 1; 1; 0.5], [1; 2; 4; 3; 5], [0.5 2 1.5], [0.2 0.3 0.8], 'cubic');
asserts.isapprox(z, [3.1036995326512571, 3.888937487435165, 4.7676723411256194], 1e-14);
% linear data is reproduced exactly
rng(7);
p = rand(30, 2);
q = 0.1 + 0.8 * rand(50, 2);
z = griddata(p(:, 1), p(:, 2), 1 + 2 * p(:, 1) - 3 * p(:, 2), q(:, 1), q(:, 2), 'cubic');
k = ~isnan(z);
asserts.istrue(nnz(k) > 30);
asserts.isapprox(z(k), 1 + 2 * q(k, 1) - 3 * q(k, 2), 1e-13);
% the convex hull test is exact, a NaN value spreads to the patches around its point
z = griddata(x, y, v, [1 1 + eps 0.3 0.3], [0.5 0.5 0 -1e-17], 'cubic');
asserts.isapprox(z([1 3]), [3.5499999999999998, 1.7787999999999999], 1e-15);
asserts.istrue(all(isnan(z([2 4]))));
asserts.istrue(all(isnan(griddata(x, y, [1; 2; NaN; 4; 5], [0.3 0.1], [0.2 0.05], 'cubic'))));
% points closer than the merge tolerance are averaged
lastwarn('');
z = griddata([x; 0.4 + 1e-9], [y; 0.6], [v; 7], 0.3, 0.2, 'cubic');
asserts.isequal(lastwarn(), _('Duplicate data points have been merged and their values averaged.'));
asserts.isapprox(z, 3.5083447288070801, 1e-12);
lastwarn('');
z = griddata([0 1 2], [0 1 2], [1 2 3], 0.5, 0.5, 'cubic');
asserts.isequal(lastwarn(), _('The underlying triangulation is empty - the points may be collinear.'));
asserts.isequal(size(z), [0, 0]);
asserts.isequal(size(griddata(x, y, v, [], [], 'cubic')), [0, 0]);
asserts.checkerror('griddata([0 1 0 0], [0 0 1 0], [0 0 0 1], [1 2 3 4], 0.2, 0.2, 0.2, ''cubic'')', ...
  sprintf(_('The ''%s'' method only supports two-dimensional data.'), 'cubic'), 'Nelson:griddata:twoDimensional');
asserts.checkerror('griddata([0 1 0], [0 0 1], single([1 2 3]), 0.2, 0.2, ''cubic'')', ...
  sprintf(_('The ''%s'' method requires double data points and values.'), 'cubic'), 'Nelson:griddata:doubleData');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], single(0.2), 0.2, ''cubic'')', ...
  _('The ''cubic'' method requires double query coordinates.'), 'Nelson:griddata:cubicQueryType');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], [0.2 NaN], [0.2 0.2], ''cubic'')', ...
  _('The ''cubic'' method requires finite query coordinates.'), 'Nelson:griddata:cubicQueryNotFinite');
asserts.checkerror('griddata([0 1 NaN], [0 0 1], [1 2 3], 0.2, 0.2, ''cubic'')', ...
  sprintf(_('The ''%s'' method requires finite data coordinates.'), 'cubic'), 'Nelson:griddata:infiniteCoordinates');
%=============================================================================
asserts.checkerror('griddata([0 1 0], [0 0 1], sparse([1 2 3]), 0.2, 0.2)', ...
  _('Input data cannot be sparse.'), 'Nelson:griddata:sparseData');
asserts.checkerror('griddata([0 1 0], [0 0 1], [1 2 3], sparse(0.2), 0.2, ''nearest'')', ...
  _('Input data cannot be sparse.'), 'Nelson:griddata:sparseData');
%=============================================================================
