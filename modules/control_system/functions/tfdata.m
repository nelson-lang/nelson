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
  % Access state-space model data
  % [a, b, c, d] = ssdata(sys)
  % [a, b, c, d, Ts] = ssdata(sys)
  narginchk(1, 2);
  nargoutchk(0, 3);
  sys = varargin{1};

  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  asVector = false;
  if nargin == 2
    option = varargin{2};
    if (ischar(option) || (isstring(option) && isscalar(option))) && strcmpi(char(option), 'v')
      asVector = true;
    else
      error('Nelson:control_system:invalidOption', 'Unknown option. Use ''v''.');
    end
  end
  sys = tf(sys);
  numerator = sys.Numerator;
  denominator = sys.Denominator;
  Ts = sys.Ts;
  % by default the coefficients are returned as cell arrays; the 'v' option
  % returns them as row vectors and requires a SISO model
  if asVector
    if ~isscalar(numerator)
      error('Nelson:control_system:notSISO', ...
        'The ''v'' option is only available for SISO models.');
    end
    numerator = numerator{1};
    denominator = denominator{1};
  end
  varargout{1} = numerator;
  if nargout > 1
    varargout{2} = denominator;
  end
  if nargout > 2
    varargout{3} = Ts;
  end
end
