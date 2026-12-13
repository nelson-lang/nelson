%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = ss2ss(varargin)
  % State coordinate transformation of a state-space model
  % sysT = ss2ss(sys, T)
  % The new state vector is xT = T * x.

  narginchk(2, 2);
  nargoutchk(0, 1);

  sys = varargin{1};
  T = varargin{2};

  if ~isa(sys, 'ss')
    error('Nelson:control_system:invalidType', '%s expected.', 'State-space model');
  end
  mustBeNumeric(T, 2);
  mustBeFinite(T, 2);

  n = size(sys.A, 1);
  if ~isequal(size(T), [n, n])
    error('Nelson:control_system:wrongSize', 'Wrong size for argument #%d: %s expected.', 2, ...
      'square matrix with as many rows as states');
  end

  sysT = sys;
  if n == 0
    varargout{1} = sysT;
    return
  end

  T = double(T);
  if rcond(T) < eps
    error('Nelson:control_system:wrongValue', 'Wrong value for argument #%d: %s expected.', 2, ...
      'invertible matrix');
  end

  sysT.A = (T * sys.A) / T;
  sysT.B = T * sys.B;
  sysT.C = sys.C / T;
  if ~isempty(sys.E)
    sysT.E = (T * sys.E) / T;
  end
  varargout{1} = sysT;
end
%=============================================================================
