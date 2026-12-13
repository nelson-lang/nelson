%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = firpm(varargin)
  % Parks-McClellan optimal equiripple FIR filter design.
  % b = firpm(n, f, a)
  % b = firpm(n, f, a, w)
  % b = firpm(n, f, a, ftype)
  % b = firpm(n, f, a, w, ftype)
  % b = firpm(..., {lgrid})
  % b = firpm(n, f, fresp, w)
  % b = firpm(n, f, fresp, w, ftype)
  % [b, err] = firpm(...)
  % [b, err, res] = firpm(...)
  narginchk(3, 6);
  nargoutchk(0, 3);
  design = parseArguments(varargin);
  order = design.order;
  bands = design.bands;

  if isempty(design.response) && ~design.antisymmetric && mod(order, 2) == 1 ...
      && bands(end) == 1 && design.amplitude(end) ~= 0
    order = order + 1;
    warning('Nelson:signal:firpm:orderIncreased', ...
      'Odd order symmetric FIR filters must have a gain of zero at the Nyquist frequency. The order is being increased by one.');
  end

  filterLength = order + 1;
  isOddLength = (mod(filterLength, 2) == 1);
  % number of cosine functions of the equivalent approximation problem
  if ~design.antisymmetric && isOddLength
    functionCount = (filterLength + 1) / 2;
  elseif design.antisymmetric && isOddLength
    functionCount = (filterLength - 1) / 2;
  else
    functionCount = filterLength / 2;
  end

  grid = frequencyGrid(functionCount, design.gridDensity, bands, design.antisymmetric, isOddLength);
  if isempty(design.response)
    [desired, weight] = piecewiseLinearResponse(bands, grid, design.weights, design.amplitude, ...
      design.differentiator);
  else
    [desired, weight] = design.response(order, bands, grid, design.weights, design.parameters{:});
    validateResponse(desired, weight, grid);
    desired = reshape(double(desired), 1, []);
    weight = reshape(double(weight), 1, []);
  end

  % The amplitude of the four linear phase types is Q(w) * P(w), where P is a
  % sum of cosines: P approximates desired ./ Q with the weight weight .* Q.
  if ~design.antisymmetric && isOddLength
    factor = ones(size(grid));
  elseif ~design.antisymmetric
    factor = cos(pi * grid / 2);
  elseif isOddLength
    factor = sin(pi * grid);
  else
    factor = sin(pi * grid / 2);
  end
  if any(factor <= 0)
    error('Nelson:signal:firpm:invalidBandEdges', ...
      'Band edges are not compatible with the symmetry of the filter.');
  end
  if numel(grid) < functionCount + 1
    error('Nelson:signal:firpm:gridTooSmall', ...
      'Frequency grid has too few points for the filter order.');
  end

  [alpha, deviation, extremal, polynomial, iterations, converged] = ...
    nelson.math.internal.firpm(functionCount, grid, desired ./ factor, weight .* factor);
  if ~converged
    warning('Nelson:signal:firpm:notConverged', ...
      'Design did not converge after %d iterations: the result may be inaccurate.', iterations);
  end

  h = impulseResponse(alpha, design.antisymmetric, isOddLength);

  varargout{1} = h;
  if nargout > 1
    varargout{2} = deviation;
  end
  if nargout > 2
    amplitude = factor .* polynomial;
    delay = exp(-1i * pi * grid * (order / 2));
    if design.antisymmetric
      response = 1i * amplitude .* delay;
    else
      response = amplitude .* delay;
    end
    res = struct();
    res.fgrid = grid(:);
    res.des = desired(:);
    res.wt = weight(:);
    res.H = response(:);
    res.error = desired(:) - amplitude(:);
    res.iextr = extremal(:);
    res.fextr = reshape(grid(extremal), [], 1);
    varargout{3} = res;
  end
end
%=============================================================================
function design = parseArguments(args)
  design = struct();
  design.order = args{1};
  design.bands = args{2};
  design.amplitude = [];
  design.response = [];
  design.parameters = {};
  design.weights = [];
  design.antisymmetric = false;
  design.differentiator = false;
  design.gridDensity = 16;

  order = design.order;
  if ~isnumeric(order) || ~isscalar(order) || ~isreal(order) || ~isfinite(order) ...
      || order ~= fix(order) || order < 3
    error('Nelson:signal:firpm:invalidOrder', 'Filter order must be an integer of 3 or more.');
  end
  design.order = double(order);

  bands = design.bands;
  if ~isnumeric(bands) || ~isreal(bands) || ~isvector(bands) || numel(bands) < 2 ...
      || mod(numel(bands), 2) ~= 0
    error('Nelson:signal:firpm:invalidBandEdges', ...
      'Band edges must be a real vector with an even number of elements.');
  end
  bands = reshape(double(bands), 1, []);
  if any(~isfinite(bands)) || any(bands < 0) || any(bands > 1)
    error('Nelson:signal:firpm:bandEdgesOutOfRange', 'Band edges must be between 0 and 1.');
  end
  if any(diff(bands) < 0)
    error('Nelson:signal:firpm:bandEdgesNotMonotonic', 'Band edges must be nondecreasing.');
  end
  if any(bands(2:2:end - 1) == bands(3:2:end))
    error('Nelson:signal:firpm:adjacentBands', 'Adjacent bands are not allowed.');
  end
  design.bands = bands;
  bandCount = numel(bands) / 2;

  third = args{3};
  if isa(third, 'function_handle')
    design.response = third;
  elseif iscell(third) && ~isempty(third) && isa(third{1}, 'function_handle')
    design.response = third{1};
    design.parameters = reshape(third(2:end), 1, []);
  elseif isnumeric(third) && isreal(third) && isvector(third)
    if numel(third) ~= numel(bands)
      error('Nelson:signal:firpm:sizeMismatch', ...
        'Band edges and amplitudes must have the same length.');
    end
    design.amplitude = reshape(double(third), 1, []);
  else
    error('Nelson:signal:firpm:invalidAmplitudes', ...
      'Amplitudes must be a real vector or a function handle.');
  end

  typeName = '';
  for k = 4:numel(args)
    value = args{k};
    if ischar(value) || (isstring(value) && isscalar(value))
      typeName = char(value);
    elseif iscell(value)
      if numel(value) ~= 1 || ~isnumeric(value{1}) || ~isscalar(value{1}) || ~isreal(value{1}) ...
          || ~isfinite(value{1}) || value{1} ~= fix(value{1}) || value{1} < 1
        error('Nelson:signal:firpm:invalidGridDensity', ...
          'Grid density must be a positive integer in a cell array.');
      end
      design.gridDensity = double(value{1});
      if design.gridDensity < 16
        warning('Nelson:signal:firpm:lowGridDensity', 'Grid density should be at least 16.');
      end
    elseif isnumeric(value)
      design.weights = value;
    else
      error('Nelson:signal:firpm:invalidArgument', 'Invalid input argument.');
    end
  end

  if isempty(design.weights)
    design.weights = ones(1, bandCount);
  else
    weights = design.weights;
    if ~isreal(weights) || ~isvector(weights) || numel(weights) ~= bandCount
      error('Nelson:signal:firpm:invalidWeights', ...
        'Weights must be a real vector with one element per band.');
    end
    weights = reshape(double(weights), 1, []);
    if any(~isfinite(weights)) || any(weights <= 0)
      error('Nelson:signal:firpm:invalidWeights', 'Weights must be positive.');
    end
    design.weights = weights;
  end

  if ~isempty(typeName)
    if strncmpi(typeName, 'hilbert', numel(typeName))
      design.antisymmetric = true;
    elseif strncmpi(typeName, 'differentiator', numel(typeName))
      design.antisymmetric = true;
      design.differentiator = true;
    else
      error('Nelson:signal:firpm:invalidFilterType', ...
        'Filter type must be ''hilbert'' or ''differentiator''.');
    end
  elseif ~isempty(design.response)
    % the response function tells which symmetry it expects
    try
      symmetry = design.response('defaults', ...
        [{design.order, design.bands, [], design.weights}, design.parameters]);
      design.antisymmetric = (ischar(symmetry) || isstring(symmetry)) && strcmpi(char(symmetry), 'odd');
    catch
      design.antisymmetric = false;
    end
  end
end
%=============================================================================
function grid = frequencyGrid(functionCount, gridDensity, bands, antisymmetric, isOddLength)
  % Dense grid over the bands, in units where 1 is the Nyquist frequency.
  % The amplitude of an antisymmetric filter is zero at 0, the amplitude of an
  % even length symmetric filter and of an odd length antisymmetric filter is
  % zero at 1: these frequencies are kept out of the grid.
  spacing = 1 / (gridDensity * functionCount);
  bandCount = numel(bands) / 2;
  zeroAtOrigin = antisymmetric;
  zeroAtNyquist = (antisymmetric == isOddLength);
  minimumCount = 11;
  pieces = cell(1, bandCount);
  for band = 1:bandCount
    lower = bands(2 * band - 1);
    upper = bands(2 * band);
    if band == 1 && zeroAtOrigin && lower < spacing
      if upper > spacing
        lower = spacing;
      else
        lower = lower + (upper - lower) / 2;
      end
    end
    if band == bandCount && zeroAtNyquist && upper > 1 - spacing
      if lower < 1 - spacing
        upper = 1 - spacing;
      else
        upper = lower + (upper - lower) / 2;
      end
    end
    if upper <= lower
      pieces{band} = lower;
    else
      count = max(ceil((upper - lower) / spacing) + 1, minimumCount);
      pieces{band} = linspace(lower, upper, count);
    end
  end
  grid = [pieces{:}];
end
%=============================================================================
function [desired, weight] = piecewiseLinearResponse(bands, grid, weights, amplitude, differentiator)
  desired = zeros(size(grid));
  weight = zeros(size(grid));
  bandCount = numel(bands) / 2;
  first = 1;
  for band = 1:bandCount
    lower = bands(2 * band - 1);
    upper = bands(2 * band);
    if band < bandCount
      last = find(grid < bands(2 * band + 1), 1, 'last');
    else
      last = numel(grid);
    end
    index = first:last;
    first = last + 1;
    if upper ~= lower
      slope = (amplitude(2 * band) - amplitude(2 * band - 1)) / (upper - lower);
      desired(index) = amplitude(2 * band - 1) + slope * (grid(index) - lower);
    else
      desired(index) = (amplitude(2 * band - 1) + amplitude(2 * band)) / 2;
    end
    if differentiator && amplitude(2 * band) >= 1e-4
      % relative error: the weight decreases as 1 / f
      weight(index) = weights(band) ./ (grid(index) / 2);
    else
      weight(index) = weights(band);
    end
  end
end
%=============================================================================
function validateResponse(desired, weight, grid)
  if ~isnumeric(desired) || ~isreal(desired) || numel(desired) ~= numel(grid) ...
      || ~isnumeric(weight) || ~isreal(weight) || numel(weight) ~= numel(grid)
    error('Nelson:signal:firpm:invalidResponseFunction', ...
      'Response function must return real desired values and weights with the size of the frequency grid.');
  end
end
%=============================================================================
function h = impulseResponse(alpha, antisymmetric, isOddLength)
  % Impulse response from the cosine coefficients of P.
  count = numel(alpha);
  if ~antisymmetric && isOddLength
    half = [alpha(end:-1:2) / 2, alpha(1)];
    h = [half, half(end - 1:-1:1)];
  elseif ~antisymmetric
    series = zeros(1, count);
    if count == 1
      series(1) = alpha(1);
    else
      series(1) = alpha(1) + alpha(2) / 2;
      series(2:count - 1) = (alpha(2:count - 1) + alpha(3:count)) / 2;
      series(count) = alpha(count) / 2;
    end
    half = series(end:-1:1) / 2;
    h = [half, half(end:-1:1)];
  elseif isOddLength
    padded = [alpha, 0, 0];
    series = zeros(1, count);
    series(1) = padded(1) - padded(3) / 2;
    series(2:count) = (padded(2:count) - padded(4:count + 2)) / 2;
    half = series(end:-1:1) / 2;
    h = [half, 0, -half(end:-1:1)];
  else
    series = zeros(1, count);
    if count == 1
      series(1) = alpha(1);
    else
      series(1) = alpha(1) - alpha(2) / 2;
      series(2:count - 1) = (alpha(2:count - 1) - alpha(3:count)) / 2;
      series(count) = alpha(count) / 2;
    end
    half = series(end:-1:1) / 2;
    h = [half, -half(end:-1:1)];
  end
end
%=============================================================================
