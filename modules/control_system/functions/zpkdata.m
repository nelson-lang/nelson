%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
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
  % [z, p, k] = zpkdata(sys, 'v')
  narginchk(1, 2);
  nargoutchk(0, 4);
  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if nargin == 2 && ~strcmpi(varargin{2}, 'v')
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 2, '''v''');
  end
  sys = zpk(sys);
  z = sys.Z;
  p = sys.P;
  if nargin == 2 && isscalar(z)
    z = z{1};
    p = p{1};
  end
  values = {z, p, sys.K, sys.Ts};
  varargout = values(1:max(nargout, 1));
end
%=============================================================================
