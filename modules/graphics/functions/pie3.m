%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pie3(varargin)
  % pie3(X), pie3(X, explode), pie3(X, labels), pie3(X, explode, labels), pie3(ax, ...):
  % a 3-D pie chart; each slice is a bottom patch, a side surface, a top patch and a label
  nargoutchk(0, 1);
  [parent, args] = graphicsParseParent(varargin);
  [fractions, explode, labels] = pie3Arguments(args);
  if isempty(parent)
    ax = newplot();
  else
    ax = newplot(parent);
  end
  held = ishold(ax);
  height = 0.35;
  edgeColor = graphicsDefaultEdgeColor();
  start = pi / 2;
  h = gobjects(1, 4 * numel(fractions));
  for k = 1:numel(fractions)
    middle = start + pi * fractions(k);
    offset = 0.1 * explode(k) * [cos(middle) sin(middle)];
    count = max(1, ceil(100 * fractions(k)));
    angles = start + 2 * pi * fractions(k) * (0:count)' / count;
    x = [0; cos(angles); 0] + offset(1);
    y = [0; sin(angles); 0] + offset(2);
    h(4 * k - 3:4 * k - 1) = sliceSolid(ax, x, y, height, k, edgeColor);
    position = (1.25 + 0.1 * explode(k)) * [cos(middle) sin(middle)];
    h(4 * k) = text(ax, position(1), position(2), labelHeight(middle, height, held), labels{k}, ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle');
    start = start + 2 * pi * fractions(k);
  end
  if ~held
    view(ax, 3);
    set(ax, 'DataAspectRatio', [1 1 1], 'XLim', [-1.2 1.2], 'YLim', [-1.2 1.2], 'ZLim', [0 height]);
    set(ax, 'Visible', 'off');
  end
  if nargout == 1
    varargout{1} = h;
  end
end
%=============================================================================
function [fractions, explode, labels] = pie3Arguments(args)
  if isempty(args) || numel(args) > 3
    error('Nelson:pie3:invalidNumberOfInputs', 'Wrong number of input arguments.');
  end
  X = args{1};
  if ~(isnumeric(X) || islogical(X)) || ~isreal(X)
    error('Nelson:pie3:nonNumericInput', 'X must be real numeric.');
  end
  X = double(X(:)');
  [explode, labels] = explodeAndLabels(args(2:end), size(X));
  if numel(explode) ~= numel(X)
    error('Nelson:pie3:explodeSizeMismatch', 'Explode must have one value per element of X.');
  end
  if ~isempty(labels) && numel(labels) ~= numel(X)
    error('Nelson:pie3:labelsSizeMismatch', 'Labels must have one text per element of X.');
  end
  [fractions, explode, labels] = sliceFractions(X, explode, labels);
end
%=============================================================================
function [explode, labels] = explodeAndLabels(args, dataSize)
  explode = zeros(dataSize);
  labels = {};
  for k = 1:numel(args)
    if iscellstr(args{k}) || isstring(args{k})
      labels = cellstr(args{k});
    elseif isnumeric(args{k}) || islogical(args{k})
      explode = double(args{k}(:)' ~= 0);
    else
      error('Nelson:pie3:invalidArgument', 'Explode must be numeric and labels text.');
    end
  end
end
%=============================================================================
function [fractions, explode, labels] = sliceFractions(X, explode, labels)
  % negative values are left out; a sum below 1 leaves part of the pie empty
  keep = ~(X < 0);
  if ~all(keep)
    warning('Nelson:pie3:negativeData', 'Ignoring negative data.');
    X = X(keep);
    explode = explode(keep);
    if ~isempty(labels)
      labels = labels(keep);
    end
  end
  total = sum(X);
  fractions = X;
  if total > 1
    fractions = X / total;
  end
  if isempty(labels)
    labels = arrayfun(@(v) sprintf('%d%%', round(100 * v)), fractions, 'UniformOutput', false);
  end
end
%=============================================================================
function h = sliceSolid(ax, x, y, height, index, edgeColor)
  n = numel(x);
  colors = index * ones(n, 1);
  common = {'FaceColor', 'flat', 'EdgeColor', edgeColor, 'CDataMapping', 'scaled'};
  h = [patch(ax, 'Faces', 1:n, 'Vertices', [x y zeros(n, 1)], 'FaceVertexCData', colors, common{:}), ...
    surface(ax, [x x], [y y], [zeros(n, 1) height * ones(n, 1)], [colors colors], common{:}), ...
    patch(ax, 'Faces', 1:n, 'Vertices', [x y height * ones(n, 1)], 'FaceVertexCData', colors, common{:})];
end
%=============================================================================
function z = labelHeight(middle, height, held)
  % in the default view, a label in front of the side wall goes down to the base
  angle = mod(middle * 180 / pi, 360);
  if ~held && angle > 166 && angle < 310
    z = 0;
  else
    z = height;
  end
end
%=============================================================================
