%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = freqs(varargin)
  % Frequency response of an analog filter.
  % h = freqs(b, a, w)
  % [h, wout] = freqs(b, a)
  % [h, wout] = freqs(b, a, n)
  % freqs(...)
  narginchk(2, 3);
  nargoutchk(0, 2);
  b = varargin{1};
  a = varargin{2};
  if ~isnumeric(b) || ~isnumeric(a) || isempty(b) || isempty(a) || ~isvector(b) || ~isvector(a)
    error('Nelson:signal:freqs:invalidCoefficients', 'Filter coefficients must be numeric vectors.');
  end
  b = reshape(double(b), 1, []);
  a = reshape(double(a), 1, []);

  pointCount = 200;
  w = [];
  if nargin == 3 && ~isempty(varargin{3})
    third = varargin{3};
    if ~isnumeric(third) || ~isreal(third)
      error('Nelson:signal:freqs:invalidFrequencies', ...
        'Third argument must be a real vector of angular frequencies or a number of points.');
    end
    if isscalar(third) && third == fix(third) && third > 0
      % a positive integer scalar is a number of points
      pointCount = double(third);
    else
      w = double(third);
    end
  end
  if isempty(w)
    w = automaticFrequencies(b, a, pointCount);
  end

  s = 1i * w;
  h = polyval(b, s) ./ polyval(a, s);

  if nargout == 0
    plotResponse(w, h);
    return
  end
  varargout{1} = h;
  if nargout > 1
    varargout{2} = w;
  end
end
%=============================================================================
function w = automaticFrequencies(b, a, pointCount)
  % Logarithmically spaced frequencies that cover the corner frequencies of
  % the filter (magnitudes of its poles and zeros) with one decade on each side.
  % The grid point closest to the natural frequency of each pair of complex
  % poles or zeros is moved onto it, so that sharp resonances are not missed.
  singularities = [roots(a); roots(b)];
  corners = abs(singularities);
  isResonant = (imag(singularities) ~= 0);
  keep = isfinite(corners) & corners > 0;
  resonances = corners(keep & isResonant);
  corners = corners(keep);
  if isempty(corners)
    lowDecade = -1;
    highDecade = 1;
  else
    lowDecade = floor(log10(min(corners))) - 1;
    highDecade = ceil(log10(max(corners))) + 1;
  end
  w = logspace(lowDecade, highDecade, pointCount).';
  if pointCount > 2
    step = (highDecade - lowDecade) / (pointCount - 1);
    for index = 1:numel(resonances)
      nearest = round((log10(resonances(index)) - lowDecade) / step) + 1;
      if nearest > 1 && nearest < pointCount
        w(nearest) = resonances(index);
      end
    end
  end
end
%=============================================================================
function plotResponse(w, h)
  w = w(:);
  h = h(:);
  subplot(2, 1, 1);
  loglog(w, abs(h));
  grid('on');
  xlabel('Frequency (rad/s)');
  ylabel('Magnitude');
  subplot(2, 1, 2);
  semilogx(w, angle(h) * 180 / pi);
  grid('on');
  xlabel('Frequency (rad/s)');
  ylabel('Phase (degrees)');
end
%=============================================================================
