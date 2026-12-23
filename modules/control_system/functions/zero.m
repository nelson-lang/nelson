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
function varargout = zero(varargin)
  % Generates zeros from SISO transfer function or SISO state space model
  % [z, gain] = zero(sys)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @zero, varargin);
    return
  end

  narginchk(1, 1);
  nargoutchk(0, 2);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if ~issiso(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'SISO LTI model');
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
    A = sys.A;
    E = sys.E;
    if isempty(E)
      E = eye(size(A, 1));
    end
    sizeOriginalA = size(A, 2);
    B = sys.B;
    C = sys.C;
    D = sys.D;
    z = eig([A, B; C, D], [E, B * 0; C * 0, D * 0]); % Get zeros
    z = z(isfinite(z)); % Remove the inf and zero values from z
    % check the length of z so we can remove some 0 0 0 from z
    if (length(z) - sizeOriginalA > 0)
      % Ok! We have more zeros that original size of A
      % Remove all 0 0 0
      z = z(z ~= 0);
      % Then add new one!
      % if sizeOriginalA - length(z) <= 0, then it will be no change
      z = [z zeros(1, sizeOriginalA - length(z))]; % add 0 if needed
    end
    gain = leadingGain(tf(sys));
  elseif isa(sys, 'tf')
    numerators = sys.Numerator;
    numerator = numerators{1};
    z = roots(numerator);
    gain = leadingGain(sys);
  elseif isa(sys, 'zpk')
    [z, gain] = zero(zpk2tf(sys));
  else
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  varargout{1} = z;
  if nargout > 1
    varargout{2} = gain;
  end
end
%=============================================================================
function gain = leadingGain(sys)
  numerator = sys.Numerator{1};
  denominator = sys.Denominator{1};
  gain = numerator(find(numerator ~= 0, 1)) / denominator(find(denominator ~= 0, 1));
  if isempty(gain)
    gain = 0;
  end
end
%=============================================================================
