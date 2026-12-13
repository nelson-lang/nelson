%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function f = ksdensityWindowedSum(kernel, centers, w, x, bw, isDensity)
  % kernel sums over the sorted data from the first value at or above x - 4*bw to the first value
  % above x + 4*bw; outside this window a value or its copies add nothing, or their whole weight to the cdf
  [c, order] = sort(centers(:, 1));
  centers = centers(order, :);
  w = w(order);
  n = numel(c);
  m = numel(x);
  lo = min(countBelowLocal(c, x - 4 * bw, true) + 1, n);
  hi = min(countBelowLocal(c, x + 4 * bw, false) + 1, n);
  before = [0; cumsum(w)];
  f = zeros(m, 1);
  if ~isDensity
    f = before(lo);
    for g = 2:size(centers, 2)
      % reflected copies decrease with the data: those below x form the end of the sorted data
      first = n + 1 - countBelowLocal(flipud(centers(:, g)), x, true);
      from = max(first, lo);
      f = f + before(n + 1) - before(first) - (before(hi + 1) - before(from)) .* (from <= hi);
    end
  end
  len = hi - lo + 1;
  first = 1;
  while first <= m
    % points whose windows hold at most 2^20 terms together, at least one point
    count = max(1, nnz(cumsum(len(first:m)) <= 2 ^ 20));
    p = (first:first + count - 1)';
    ends = cumsum(len(p));
    starts = ends - len(p) + 1;
    point = zeros(ends(end), 1);
    point(starts) = 1;
    point = cumsum(point);
    index = lo(p(point)) + (1:ends(end))' - starts(point);
    z = x(p(point));
    s = zeros(count, 1);
    for g = 1:size(centers, 2)
      v = ksdensityKernel(kernel, (z - centers(index, g)) / bw, ~isDensity);
      s = s + accumarray(point, w(index) .* v, [count, 1]);
    end
    f(p) = f(p) + s;
    first = first + count;
  end
  if isDensity
    f = f / bw;
  end
end
%=============================================================================
function count = countBelowLocal(c, v, strict)
  % number of sorted values c below each v, or at most v when strict is false
  m = numel(v);
  if strict
    % a stable sort keeps each v before the values c equal to it
    [~, order] = sort([v(:); c(:)]);
    isPoint = order <= m;
    pointIndex = order(isPoint);
  else
    [~, order] = sort([c(:); v(:)]);
    isPoint = order > numel(c);
    pointIndex = order(isPoint) - numel(c);
  end
  count = zeros(m, 1);
  count(pointIndex) = find(isPoint) - (1:m)';
end
%=============================================================================
