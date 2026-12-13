%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = zplane(varargin)
  % Zero-pole plot of a discrete-time system.
  % zplane(z, p)
  % zplane(b, a)
  % zplane(ax, ...)
  % [hz, hp, ht] = zplane(...)
  narginchk(1, 3);
  nargoutchk(0, 3);
  args = varargin;
  ax = [];
  if isscalar(args{1}) && ~isnumeric(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args = args(2:end);
  end
  if isempty(args) || numel(args) > 2
    error('Nelson:signal:zplane:invalidArguments', 'Zeros and poles, or filter coefficients, expected.');
  end
  if ~isnumeric(args{1})
    error('Nelson:signal:zplane:unsupportedInput', ...
      'Filter objects are not supported: zeros and poles, or filter coefficients, expected.');
  end
  z = args{1};
  p = [];
  if numel(args) > 1
    p = args{2};
    if ~isnumeric(p)
      error('Nelson:signal:zplane:invalidArguments', 'Zeros and poles, or filter coefficients, expected.');
    end
  end
  if ndims(z) > 2 || ndims(p) > 2
    error('Nelson:signal:zplane:invalidArguments', 'Zeros and poles, or filter coefficients, expected.');
  end
  z = double(z);
  p = double(p);

  if areCoefficients(z, p)
    % row vectors: coefficients, in decreasing powers of z, of the numerator
    % and of the denominator of a transfer function in powers of z^(-1)
    b = z;
    a = p;
    if isempty(a)
      a = 1;
    end
    count = max(numel(b), numel(a));
    b = [b, zeros(1, count - numel(b))];
    a = [a, zeros(1, count - numel(a))];
    z = roots(b);
    p = roots(a);
  end

  if isempty(ax)
    ax = newplot();
  end
  [hz, hp, ht] = drawZerosAndPoles(ax, z, p);
  if nargout > 0
    varargout{1} = hz;
  end
  if nargout > 1
    varargout{2} = hp;
  end
  if nargout > 2
    varargout{3} = ht;
  end
end
%=============================================================================
function tf = areCoefficients(z, p)
  % Columns (and matrices) hold zeros and poles, rows hold coefficients.
  zIsRow = (size(z, 1) == 1) || isempty(z);
  pIsRow = (size(p, 1) == 1) || isempty(p);
  tf = zIsRow && pIsRow && (numel(z) > 1 || numel(p) > 1);
end
%=============================================================================
function [hz, hp, ht] = drawZerosAndPoles(ax, z, p)
  z(~isfinite(z)) = NaN;
  p(~isfinite(p)) = NaN;
  wasHeld = ishold(ax);
  hold(ax, 'on');

  % unit circle and axes of the complex plane
  theta = linspace(0, 2 * pi, 361);
  [xLimits, yLimits] = planeLimits(z, p);
  guideColor = [0.5, 0.5, 0.5];
  hCircle = plot(ax, cos(theta), sin(theta), ':', 'Color', guideColor);
  hReal = plot(ax, xLimits, [0, 0], ':', 'Color', guideColor);
  hImaginary = plot(ax, [0, 0], yLimits, ':', 'Color', guideColor);
  ht = [hCircle; hReal; hImaginary];

  hz = [];
  if ~isempty(z)
    hz = plot(ax, real(z), imag(z), 'o', 'MarkerSize', 7);
  end
  hp = [];
  if ~isempty(p)
    hp = plot(ax, real(p), imag(p), 'x', 'MarkerSize', 8);
  end

  % multiplicity of the repeated zeros and poles
  offset = 0.03 * (xLimits(2) - xLimits(1));
  for column = 1:size(z, 2)
    ht = [ht; multiplicityLabels(ax, z(:, column), offset)];
  end
  for column = 1:size(p, 2)
    ht = [ht; multiplicityLabels(ax, p(:, column), offset)];
  end

  axis(ax, 'equal');
  ax.XLim = xLimits;
  ax.YLim = yLimits;
  box(ax, 'on');
  xlabel(ax, 'Real Part');
  ylabel(ax, 'Imaginary Part');
  if ~wasHeld
    hold(ax, 'off');
  end
end
%=============================================================================
function [xLimits, yLimits] = planeLimits(z, p)
  values = [z(:); p(:)];
  values = values(isfinite(values));
  extentReal = max([1; abs(real(values))]);
  extentImaginary = max([1; abs(imag(values))]);
  xLimits = 1.1 * extentReal * [-1, 1];
  yLimits = 1.1 * extentImaginary * [-1, 1];
end
%=============================================================================
function handles = multiplicityLabels(ax, values, offset)
  handles = [];
  values = values(isfinite(values));
  tolerance = 1e-3;
  remaining = true(numel(values), 1);
  for index = 1:numel(values)
    if ~remaining(index)
      continue
    end
    members = remaining & abs(values - values(index)) <= tolerance * max(abs(values(index)), 1);
    remaining(members) = false;
    count = sum(members);
    if count > 1
      location = mean(values(members));
      label = text(real(location) + offset, imag(location) + offset, sprintf('%d', count), ...
        'Parent', ax);
      handles = [handles; label];
    end
  end
end
%=============================================================================
