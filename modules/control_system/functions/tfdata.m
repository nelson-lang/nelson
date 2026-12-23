%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = tfdata(varargin)
  % Access transfer function data
  % [num, den] = tfdata(sys)
  % [num, den, Ts] = tfdata(sys)
  % [num, den] = tfdata(sys, 'v')
  narginchk(1, 2);
  nargoutchk(0, 3);
  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if nargin == 2 && ~strcmpi(varargin{2}, 'v')
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 2, '''v''');
  end
  sys = tf(sys);
  numerator = sys.Numerator;
  denominator = sys.Denominator;
  if nargin == 2 && isscalar(numerator)
    numerator = numerator{1};
    denominator = denominator{1};
  end
  values = {numerator, denominator, sys.Ts};
  varargout = values(1:max(nargout, 1));
end
%=============================================================================
