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
function varargout = dcgain(varargin)
  % Generates the low frequency gain of a state space model or a transfer function
  % dc = dcgain(sys)
  if lti.isModelArray(varargin{:})
    varargout = lti.mapOutputs(nargout, @dcgain, varargin);
    return
  end

  narginchk(1, 1);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  if isa(sys, 'tf')
    for i = 1:size(sys, 1)
      for j = 1:size(sys, 2)
        % Get necessary info
        % Get the static gain
        numerators = sys.Numerator;
        denominators = sys.Denominator;
        numerator = numerators{i, j};
        denominator = denominators{i, j};
        if sys.Ts == 0
          dc(i, j) = numerator(length(numerator)) / denominator(length(denominator));
        else
          dc(i, j) = sum(numerator) / sum(denominator);
        end
        % If divided by zero - Is not a number
        if isnan(dc(i, j))
          disp(sprintf('Divided my zero - dcgain (%i, %i) set to 0', i, j))
          dc(i, j) = 0;
        end
      end
    end
  elseif isa(sys, 'ss')
    A = sys.A;
    B = sys.B;
    C = sys.C;
    D = sys.D;
    if sys.Ts ~= 0 && ~isempty(A)
      E = sys.E;
      if isempty(E)
        E = eye(size(A, 1));
      end
      A = A - E;
    end
    dc = C * inv(-A) * B + D;
  elseif isa(sys, 'zpk')
    dc = dcgain(zpk2tf(sys));
  else
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  varargout{1} = dc;
end
