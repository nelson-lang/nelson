%=============================================================================
% Copyright (c) 2017 September Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pole(varargin)
  % Generates poles from transfer functions or state space models
  % p = pole(sys)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @pole, varargin);
    return
  end

  narginchk(1, 1);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  if isa(sys, 'ss')
    if ~isempty(sys.InternalDelay)
      warning('Nelson:control_system:ignoredDelay', ...
        _('The internal delays are ignored to compute the poles or the zeros.'));
      sys = lti.undelayed(sys);
    end
    if ~isempty(sys.E)
      [~, sys] = isproper(sys);
    end
    if isempty(sys.E)
      p = eig(sys.A);
    else
      p = eig(sys.A, sys.E);
      p = p(isfinite(p));
    end
  elseif isa(sys, 'zpk')
    poles = sys.P;
    p = vertcat(poles{:});
  else
    poles = cellfun(@(den) roots(den), sys.Denominator, 'UniformOutput', false);
    p = vertcat(poles{:});
  end
  varargout{1} = p;
end
