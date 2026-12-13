%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = zpkdata(varargin)
  % Access zero-pole-gain data
  % [z, p, k] = zpkdata(sys)
  % [z, p, k, Ts] = zpkdata(sys)
  % [z, p, k, Ts] = zpkdata(sys, 'v')

  narginchk(1, 2);
  nargoutchk(0, 4);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  asVector = false;
  if nargin > 1
    asVector = parseVectorFlag(varargin{2});
  end

  if isa(sys, 'zpk')
    z = sys.Z;
    p = sys.P;
    k = sys.K;
    for idx = 1:numel(z)
      z{idx} = z{idx}(:);
      p{idx} = p{idx}(:);
    end
  else
    [z, p, k] = zeroPoleGainFromTransferFunction(tf(sys));
  end

  if asVector && isscalar(z)
    z = z{1};
    p = p{1};
  end

  varargout{1} = z;
  if nargout > 1
    varargout{2} = p;
  end
  if nargout > 2
    varargout{3} = k;
  end
  if nargout > 3
    varargout{4} = sys.Ts;
  end
end
%=============================================================================
function asVector = parseVectorFlag(value)
  if isstring(value) && isscalar(value)
    value = char(value);
  end
  if ~(ischar(value) && strcmpi(value, 'v'))
    error('Nelson:control_system:invalidFlag', 'Wrong value for argument #%d: %s expected.', 2, '''v''');
  end
  asVector = true;
end
%=============================================================================
function [z, p, k] = zeroPoleGainFromTransferFunction(sys)
  numerators = sys.Numerator;
  denominators = sys.Denominator;
  [ny, nu] = size(numerators);
  z = cell(ny, nu);
  p = cell(ny, nu);
  k = zeros(ny, nu);
  for i = 1:ny
    for j = 1:nu
      numerator = removeLeadingZeros(numerators{i, j});
      denominator = removeLeadingZeros(denominators{i, j});
      if isempty(numerator)
        z{i, j} = zeros(0, 1);
        p{i, j} = zeros(0, 1);
        k(i, j) = 0;
      else
        z{i, j} = reshape(roots(numerator), [], 1);
        p{i, j} = reshape(roots(denominator), [], 1);
        k(i, j) = numerator(1) / denominator(1);
      end
    end
  end
end
%=============================================================================
function coefficients = removeLeadingZeros(coefficients)
  coefficients = coefficients(:).';
  first = find(coefficients ~= 0, 1);
  if isempty(first)
    coefficients = [];
  else
    coefficients = coefficients(first:end);
  end
end
%=============================================================================
