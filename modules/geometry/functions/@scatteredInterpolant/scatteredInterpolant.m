%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef scatteredInterpolant
  properties
    Points = []
    Values = []
    Method = 'linear'
    ExtrapolationMethod = 'none'
  end

  properties (Hidden)
    Triangulation = []
  end

  methods
    function obj = scatteredInterpolant(varargin)
      if nargin == 0
        return
      end
      [points, values, method, extrap] = parseInputs(varargin{:});
      [obj.Points, obj.Values] = prepareData(double(points), values(:));
      obj.Method = method;
      obj.ExtrapolationMethod = extrap;
      % every method needs the convex hull to tell the queries outside it
      try
        obj.Triangulation = delaunayn(obj.Points);
      catch
        warning('Nelson:scatteredInterpolant:emptyTriangulation', ...
          'The underlying triangulation is empty - the points may be collinear.');
        obj.Triangulation = [];
      end
    end

    function obj = set.Method(obj, value)
      obj.Method = checkInterpolationMethod(value);
    end

    function obj = set.ExtrapolationMethod(obj, value)
      obj.ExtrapolationMethod = checkExtrapolationMethod(value);
    end

    vq = evaluate(obj, varargin)
    varargout = subsref(obj, s)
  end

  methods (Static, Hidden)
    [outside, onHull] = outsideHull(points, tri, query)
  end
end
%=============================================================================
function [points, values, method, extrap] = parseInputs(varargin)
  method = 'linear';
  extrap = '';
  if nargin >= 3 && isText(varargin{end - 1})
    method = checkInterpolationMethod(varargin{end - 1});
    extrap = checkExtrapolationMethod(varargin{end});
    varargin = varargin(1:end - 2);
  elseif nargin >= 2 && isText(varargin{end})
    method = checkInterpolationMethod(varargin{end});
    varargin = varargin(1:end - 1);
  end
  if length(varargin) == 2
    points = varargin{1};
    values = varargin{2};
  elseif length(varargin) == 3
    points = [varargin{1}(:), varargin{2}(:)];
    values = varargin{3};
  elseif length(varargin) == 4
    points = [varargin{1}(:), varargin{2}(:), varargin{3}(:)];
    values = varargin{4};
  else
    error('Nelson:geometry:wrongNumberInputArguments', 'Wrong number of input arguments.');
  end
  if isempty(extrap)
    % the 'nearest' method extrapolates with 'nearest' by default, the other methods with 'linear'
    extrap = 'linear';
    if strcmp(method, 'nearest')
      extrap = 'nearest';
    end
  end
end
%=============================================================================
function [points, values] = prepareData(points, values)
  if size(points, 1) ~= numel(values)
    error('Nelson:scatteredInterpolant:pointsValuesMismatch', ...
      'The number of data points and values must match.');
  end
  if ~all(isfinite(points(:)))
    error('Nelson:scatteredInterpolant:nonFiniteCoordinates', 'Data point coordinates must be finite.');
  end
  % identical points keep their first occurrence and the mean of their values
  [uniquePoints, ~, group] = unique(points, 'rows', 'stable');
  if size(uniquePoints, 1) < size(points, 1)
    values = accumarray(group, values) ./ accumarray(group, 1);
    points = uniquePoints;
    warning('Nelson:scatteredInterpolant:duplicateDataPoints', ...
      'Duplicate data points have been merged and their values averaged.');
  end
end
%=============================================================================
function tf = isText(value)
  tf = ischar(value) || (isa(value, 'string') && isscalar(value));
end
%=============================================================================
