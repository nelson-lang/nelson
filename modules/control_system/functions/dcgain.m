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

  narginchk(1, 1);
  nargoutchk(0, 1);

  sys = varargin{1};
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  if isa(sys, 'tf')
    isDiscrete = (sys.Ts ~= 0);
    numerators = sys.Numerator;
    denominators = sys.Denominator;
    for i = 1:size(sys, 1)
      for j = 1:size(sys, 2)
        numerator = numerators{i, j};
        denominator = denominators{i, j};
        if isDiscrete
          % discrete-time static gain is the transfer function at z = 1
          dc(i, j) = sum(numerator) / sum(denominator);
        else
          % continuous-time static gain is the transfer function at s = 0
          dc(i, j) = numerator(length(numerator)) / denominator(length(denominator));
        end
        if isnan(dc(i, j))
          dc(i, j) = 0;
        end
      end
    end
  elseif isa(sys, 'ss')
    A = sys.A;
    B = sys.B;
    C = sys.C;
    D = sys.D;
    if sys.Ts ~= 0
      % discrete-time static gain evaluates the model at z = 1
      dc = C * ((eye(size(A)) - A) \ B) + D;
    else
      dc = C * ((-A) \ B) + D;
    end
  elseif isa(sys, 'zpk')
    dc = dcgain(zpk2tf(sys));
  else
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  varargout{1} = dc;
end
