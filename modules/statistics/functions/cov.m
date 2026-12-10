%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function C = cov(varargin)
  % C = cov(A)
  % C = cov(A, w)
  % C = cov(A, B)
  % C = cov(A, B, w)
  if nargin < 1
    error('Nelson:notEnoughInputs', 'Not enough input arguments.');
  end
  if nargin > 3
    error('Nelson:tooManyInputs', 'Too many input arguments.');
  end
  % single data are computed in double and rounded once to single: the single accumulations of
  % 1e7 values near 1000 give a covariance that is wrong by several orders of magnitude
  if any(cellfun(@(argument) isa(argument, 'single'), varargin))
    for k = 1:nargin
      if isa(varargin{k}, 'single')
        varargin{k} = double(varargin{k});
      end
    end
    C = single(cov(varargin{:}));
    return
  end
  w = 0;
  if nargin == 1
    A = varargin{1};
    if isempty(A)
      C = NaN;
    elseif isvector(A)
      nobs = length(A);
      r = 1 / (nobs - 1);
      % squared deviations from the mean: the variance of complex data is real and >= 0, and
      % there is no cancellation between norm(A)^2 and nobs * |mean(A)|^2
      deviations = A(:) - mean(A(:));
      C = r * real(deviations' * deviations);
    else
      nobs = size(A, 'r');
      m = nobs;
      if nobs > 1
        nobs = nobs - 1;
      end
      ac = A - sum(A, 1) ./ m;
      C = (ac' * ac) ./ nobs;
      if isscalar(C)
        C = real(C);
      end
    end
    return
  end
  if nargin == 2
    A = varargin{1};
    wOrB = varargin{2};
    if isscalar(A) && isscalar(wOrB)
      if wOrB == 0 || wOrB == 1
        C = 0;
      else
        C = zeros(2, 2);
      end
      return
    else
      B = wOrB;
    end
  end
  if nargin == 3
    A = varargin{1};
    B = varargin{2};
    w = varargin{3};
  end

  if ~(w == 0 || w == 1)
    error('Nelson:statistics:invalidValue:wrongValueNArgument01', 'Wrong value for #%d argument: 0 or 1 expected.', 3);
  end

  A = A(:);
  B = B(:);
  if (length(A) ~= length(B))
    error('Nelson:statistics:arguments12SameLength', 'arguments #%d and #%d must have same length.', 1, 2);
  end
  nobs = length(A);
  if w == 1
    r = 1 / nobs;
  else
    r = 1 / (nobs - 1);
  end
  A = A - mean(A);
  B = B - mean(B);
  C = r * [real(A' * A), A' * B; 0, real(B' * B)];
  C(2, 1) = conj(C(1, 2));
end
%=============================================================================
