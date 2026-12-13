%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [out1, out2, out3] = griddata(varargin)
  nargoutchk(0, 3);
  narginchk(4, 8);
  if any(cellfun(@issparse, varargin))
    error('Nelson:griddata:sparseData', 'Input data cannot be sparse.');
  end
  [points, values, query, xq, yq, method] = parseInputs(varargin{:});
  if ~isreal(points) || ~isreal(query)
    error('Nelson:griddata:complexCoordinates', 'Point coordinates must be real.');
  end
  vq = interpolateValues(points, values, query, method);
  if isempty(vq)
    % no query, or collinear points, give an empty result
    vq = [];
  else
    vq = reshape(vq, size(xq));
  end
  if nargout <= 1
    out1 = vq;
  else
    out1 = xq;
    out2 = yq;
    out3 = vq;
  end
end
%=============================================================================
function vq = interpolateValues(points, values, query, method)
  if any(strcmp(method, {'v4', 'cubic'}))
    if size(points, 2) ~= 2
      error('Nelson:griddata:twoDimensional', 'The ''%s'' method only supports two-dimensional data.', method);
    end
    if strcmp(method, 'v4')
      vq = biharmonicSpline(points, values, query);
    else
      vq = cubicInterpolation(points, values, query);
    end
  else
    % 'nearest' also gives values outside the convex hull, the other methods give NaN there
    extrapolation = 'none';
    if strcmp(method, 'nearest')
      extrapolation = 'nearest';
    end
    interpolant = scatteredInterpolant(points, values, method, extrapolation);
    vq = evaluate(interpolant, query);
  end
end
%=============================================================================
function [points, values, query, xq, yq, method] = parseInputs(varargin)
  method = 'linear';
  if ischar(varargin{end}) || (isa(varargin{end}, 'string') && isscalar(varargin{end}))
    method = checkMethod(varargin{end});
    varargin = varargin(1:end - 1);
  end
  if length(varargin) == 4
    points = varargin{1};
    values = varargin{2}(:);
    [xq, yq] = queryGrid(varargin{3}, varargin{4});
    query = [xq(:), yq(:)];
  elseif length(varargin) == 5
    [x, y, values] = dataGrid(varargin{1}, varargin{2}, varargin{3});
    points = [x, y];
    [xq, yq] = queryGrid(varargin{4}, varargin{5});
    query = [xq(:), yq(:)];
  elseif length(varargin) == 7
    [points, values, query, xq, yq] = spaceInputs(varargin{:});
  else
    error('Nelson:geometry:wrongNumberInputArguments', 'Wrong number of input arguments.');
  end
end
%=============================================================================
function [points, values, query, xq, yq] = spaceInputs(x, y, z, v, xq, yq, zq)
  if ~isequal(size(xq), size(yq), size(zq))
    error('Nelson:griddata:querySizeMismatch3D', 'Query coordinates must have the same size.');
  end
  points = [x(:), y(:), z(:)];
  values = v(:);
  query = [xq(:), yq(:), zq(:)];
end
%=============================================================================
function method = checkMethod(name)
  % the griddata method name is not case sensitive
  method = lower(char(name));
  if ~any(strcmp(method, {'linear', 'nearest', 'natural', 'cubic', 'v4'}))
    error('Nelson:griddata:invalidMethod', ...
      'Method must be ''linear'', ''nearest'', ''natural'', ''cubic'' or ''v4''.');
  end
end
%=============================================================================
function [x, y, v] = dataGrid(x, y, v)
  % x and y vectors matching the columns and rows of v describe a grid of samples
  if isvector(x) && isvector(y) && ismatrix(v) && ~isequal(size(x), size(v)) && ...
      numel(x) == size(v, 2) && numel(y) == size(v, 1)
    [x, y] = meshgrid(x, y);
  elseif numel(x) ~= numel(v) || numel(y) ~= numel(v)
    error('Nelson:griddata:dataSizeMismatch', ...
          'X and Y must have as many elements as V, or be vectors matching the columns and rows of V.');
  end
  x = x(:);
  y = y(:);
  v = v(:);
end
%=============================================================================
function [xq, yq] = queryGrid(xq, yq)
  % a row vector and a column vector of query coordinates describe a grid
  if ~isequal(size(xq), size(yq))
    if (isrow(xq) && iscolumn(yq)) || (iscolumn(xq) && isrow(yq))
      [xq, yq] = meshgrid(xq, yq);
    else
      error('Nelson:griddata:querySizeMismatch', ...
            'Query coordinates must have the same size, or be a row vector and a column vector.');
    end
  end
  if ~ismatrix(xq)
    error('Nelson:griddata:queryHigherDimensions', 'Query coordinates must be vectors or matrices.');
  end
end
%=============================================================================
function vq = biharmonicSpline(points, values, query)
  % sum of Green functions of the biharmonic operator centered on the data points,
  % g(r) = r^2 (log(r) - 1), whose weights make the surface pass through the data values
  checkDoubleData(points, values, 'v4');
  if isinteger(query)
    error('Nelson:griddata:v4QueryType', 'The ''v4'' method requires double or single query coordinates.');
  end
  if isempty(values)
    error('Nelson:griddata:v4NoData', 'The ''v4'' method requires at least one data point.');
  end
  checkDataSize(points, values);
  [points, values] = mergeDuplicatePoints(points, values, 'v4');
  n = size(points, 1);
  x = points(:, 1);
  y = points(:, 2);
  r = hypot(x - x.', y - y.');
  green = r .^ 2 .* (log(r) - 1);
  green(1:n + 1:end) = 0;
  weights = green \ values;
  nq = size(query, 1);
  vq = zeros(nq, 1, 'like', weights);
  % blocks of queries bound the size of the distance matrix
  blockSize = max(1, floor(2 ^ 20 / n));
  for first = 1:blockSize:nq
    rows = first:min(first + blockSize - 1, nq);
    r = hypot(query(rows, 1) - x.', query(rows, 2) - y.');
    green = r .^ 2 .* (log(r) - 1);
    green(r == 0) = 0;
    vq(rows) = double(green * weights);
  end
end
%=============================================================================
function vq = cubicInterpolation(points, values, query)
  % C1 surface made of one cubic patch per Delaunay triangle, through the data values,
  % with the gradient at each data point averaged from the planes of the triangles
  % around it, weighted by their areas; NaN outside the convex hull
  checkDoubleData(points, values, 'cubic');
  if ~isa(query, 'double')
    error('Nelson:griddata:cubicQueryType', 'The ''cubic'' method requires double query coordinates.');
  end
  checkDataSize(points, values);
  if ~all(isfinite(points(:)))
    error('Nelson:griddata:infiniteCoordinates', 'The ''%s'' method requires finite data coordinates.', 'cubic');
  end
  if ~all(isfinite(query(:)))
    error('Nelson:griddata:cubicQueryNotFinite', 'The ''cubic'' method requires finite query coordinates.');
  end
  [points, values] = mergeDuplicatePoints(points, values, 'cubic');
  try
    tri = delaunayn(points);
  catch
    warning('Nelson:griddata:emptyTriangulation', ...
      'The underlying triangulation is empty - the points may be collinear.');
    vq = [];
    return
  end
  nq = size(query, 1);
  vq = NaN(nq, 1);
  if nq == 0
    return
  end
  [simplexId, bary] = tsearchn(points, tri, query);
  % the queries found within the tolerance of tsearchn are kept when they are inside the
  % convex hull or on it by exact orientation tests
  inside = ~isnan(simplexId);
  inside(inside) = ~scatteredInterpolant.outsideHull(points, tri, query(inside, :));
  if any(inside)
    gradients = vertexGradients(points, tri, values);
    vq(inside) = cubicPatch(points, tri(simplexId(inside), :), values, gradients, ...
      query(inside, :), bary(inside, :));
  end
end
%=============================================================================
function gradients = vertexGradients(points, tri, values)
  % area times the gradient of a triangle plane is half of a cross product, so the
  % weighted mean needs no division by each area
  e1 = points(tri(:, 2), :) - points(tri(:, 1), :);
  e2 = points(tri(:, 3), :) - points(tri(:, 1), :);
  d1 = values(tri(:, 2)) - values(tri(:, 1));
  d2 = values(tri(:, 3)) - values(tri(:, 1));
  twiceArea = e1(:, 1) .* e2(:, 2) - e1(:, 2) .* e2(:, 1);
  s = sign(twiceArea);
  gx = s .* (d1 .* e2(:, 2) - d2 .* e1(:, 2));
  gy = s .* (d2 .* e1(:, 1) - d1 .* e2(:, 1));
  n = size(points, 1);
  corners = tri(:);
  weight = accumarray(corners, repmat(abs(twiceArea), 3, 1), [n, 1]);
  gradients = [accumarray(corners, repmat(gx, 3, 1), [n, 1]), ...
               accumarray(corners, repmat(gy, 3, 1), [n, 1])] ./ weight;
end
%=============================================================================
function vq = cubicPatch(points, corners, values, gradients, query, b)
  % cubic Bezier triangle through the values and gradients at the corners, with the center
  % control point that reproduces quadratics, plus for each edge a rational term that makes
  % the derivative across the edge vary linearly along it, so that the patches of two
  % neighbor triangles join with the same gradient
  p = cell(1, 3);
  f = cell(1, 3);
  g = cell(1, 3);
  for i = 1:3
    p{i} = points(corners(:, i), :);
    f{i} = values(corners(:, i));
    g{i} = gradients(corners(:, i), :);
  end
  % c{i, j} is the control point next to corner i on the edge toward corner j
  c = cell(3, 3);
  edgeSum = 0;
  for i = 1:3
    c{i, i} = f{i};
    for j = [1:i - 1, i + 1:3]
      c{i, j} = f{i} + sum(g{i} .* (p{j} - p{i}), 2) / 3;
      edgeSum = edgeSum + c{i, j};
    end
  end
  center = edgeSum / 4 - (f{1} + f{2} + f{3}) / 6;
  product = b(:, 1) .* b(:, 2) .* b(:, 3);
  vq = 6 * center .* product;
  for i = 1:3
    vq = vq + f{i} .* b(:, i) .^ 3;
    for j = [1:i - 1, i + 1:3]
      vq = vq + 3 * c{i, j} .* b(:, i) .^ 2 .* b(:, j);
    end
  end
  for k = 1:3
    i = mod(k, 3) + 1;
    j = mod(k + 1, 3) + 1;
    % barycentric steps (lambda - 1, -lambda, 1) move from the edge i-j toward corner k
    % along its normal; d0, d1 and d2 are the Bezier coefficients of the derivative across
    % the edge, whose quadratic part the rational term cancels
    edge = p{j} - p{i};
    lambda = sum((p{k} - p{i}) .* edge, 2) ./ sum(edge .* edge, 2);
    d0 = (lambda - 1) .* c{i, i} - lambda .* c{i, j} + c{i, k};
    d1 = (lambda - 1) .* c{i, j} - lambda .* c{j, i} + center;
    d2 = (lambda - 1) .* c{j, i} - lambda .* c{j, j} + c{j, k};
    denominator = (1 - b(:, i)) .* (1 - b(:, j));
    term = product .* b(:, i) .* b(:, j) ./ denominator;
    term(denominator == 0) = 0;
    vq = vq - 6 * (d1 - (d0 + d2) / 2) .* term;
  end
  % a query on a data point gets its value
  for i = 1:3
    at = all(query == p{i}, 2);
    vq(at) = f{i}(at);
  end
end
%=============================================================================
function checkDoubleData(points, values, method)
  if ~isa(points, 'double') || ~isa(values, 'double')
    error('Nelson:griddata:doubleData', 'The ''%s'' method requires double data points and values.', method);
  end
end
%=============================================================================
function checkDataSize(points, values)
  if size(points, 1) ~= numel(values)
    error('Nelson:griddata:pointsValuesMismatch', 'The number of data points and values must match.');
  end
end
%=============================================================================
function [points, values] = mergeDuplicatePoints(points, values, method)
  % points closer on both axes than the cube root of eps(half the data range) are
  % merged into one point at their mean position, with the mean of their values.
  % In (y, x) order, the first point not yet merged takes the next ones close to it.
  tolerance = eps(0.5 * (max(points, [], 1) - min(points, [], 1))) .^ (1 / 3);
  if any(isnan(tolerance))
    error('Nelson:griddata:infiniteCoordinates', 'The ''%s'' method requires finite data coordinates.', method);
  end
  [~, order] = sortrows(points(:, [2, 1]));
  sorted = points(order, :);
  [group, merged] = closeGroups(sorted, tolerance);
  if ~any(merged)
    return
  end
  [~, ~, id] = unique(group);
  count = accumarray(id, 1);
  points = [accumarray(id, sorted(:, 1)), accumarray(id, sorted(:, 2))] ./ count;
  values = accumarray(id, values(order)) ./ count;
  warning('Nelson:griddata:duplicateDataPoints', 'Duplicate data points have been merged and their values averaged.');
end
%=============================================================================
function [group, merged] = closeGroups(sorted, tolerance)
  % group(j) is the first point of the merge group of point j, in (y, x) sorted order
  n = size(sorted, 1);
  group = (1:n)';
  merged = false(n, 1);
  near = diff(sorted(:, 2)) <= tolerance(2);
  for k = find([near; false] | [false; near])'
    if ~merged(k)
      % y is sorted, so the next points close in y are the ones right after k
      j = (k + 1:k + nnz(sorted(k + 1:end, 2) - sorted(k, 2) <= tolerance(2)))';
      j = j(~merged(j) & abs(sorted(j, 1) - sorted(k, 1)) <= tolerance(1));
      group(j) = k;
      merged(j) = true;
    end
  end
end
%=============================================================================
