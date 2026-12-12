%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = rose(varargin)
  % rose(theta), rose(theta, n), rose(theta, centers), rose(ax, ...):
  % angle histogram drawn with polar; [t, r] = rose(...) gives the outline only
  narginchk(1, 3);
  nargoutchk(0, 2);
  [parent, args] = graphicsParseParent(varargin);
  [theta, bins] = roseArguments(args);
  [edges, angles] = binEdges(mod(theta, 2 * pi), bins);
  counts = histc(angles, edges);
  [t, r] = sectorOutline(edges, counts(1:numel(edges) - 1));
  if nargout == 2
    varargout = {t, r};
  else
    h = polarLine(parent, t, r);
    if nargout == 1
      varargout = {h};
    end
  end
end
%=============================================================================
function [theta, bins] = roseArguments(args)
  if isempty(args) || numel(args) > 2
    error('Nelson:rose:invalidNumberOfInputs', 'Wrong number of input arguments.');
  end
  if ~all(cellfun(@isnumeric, args))
    error('Nelson:rose:nonNumericInput', 'Input arguments must be numeric.');
  end
  if ~isvector(args{1})
    error('Nelson:rose:notVector', 'Theta must be a vector.');
  end
  theta = double(args{1}(:)');
  bins = 20;
  if numel(args) == 2
    bins = double(args{2});
  end
end
%=============================================================================
function [t, r] = sectorOutline(edges, counts)
  % each sector: from the centre, out along one edge, back along the other
  n = numel(edges) - 1;
  t = zeros(1, 4 * n);
  r = zeros(1, 4 * n);
  t(2:4:end) = edges(1:n);
  t(3:4:end) = edges(2:n + 1);
  r(2:4:end) = counts;
  r(3:4:end) = counts;
end
%=============================================================================
function h = polarLine(parent, t, r)
  if isempty(parent)
    h = polar(t, r);
  else
    h = polar(parent, t, r);
  end
end
%=============================================================================
function [edges, angles] = binEdges(angles, bins)
  % n equal sectors from 0, or sectors centred on the given angles
  if isscalar(bins)
    if ~(bins >= 1 && bins == fix(bins))
      error('Nelson:rose:invalidBins', 'The number of bins must be a positive integer.');
    end
    edges = (0:bins) * 2 * pi / bins;
    return
  end
  centers = sort(mod(bins(:)', 2 * pi));
  following = [centers(2:end), centers(1) + 2 * pi];
  middles = (centers + following) / 2;
  edges = [middles, middles(1) + 2 * pi];
  angles = mod(angles - middles(1), 2 * pi) + middles(1);
end
%=============================================================================
