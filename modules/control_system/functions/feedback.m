%=============================================================================
% Copyright (c) 2017 October Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function model = feedback(varargin)
  % Computes the new transfer function or state space model of serial connection
  % model = feedback(sys1, sys2)
  % model = feedback(sys1, sys2, sign)
  narginchk(2, 3);
  nargoutchk(0, 1);

  sys1 = varargin{1};
  sys2 = varargin{2};
  if isnumeric(sys1) && islti(sys2)
    if isa(sys2, 'ss')
      sys1 = ss(sys1);
    else
      sys1 = tf(sys1);
    end
  elseif isnumeric(sys2) && islti(sys1)
    if isa(sys1, 'ss')
      sys2 = ss(sys2);
    else
      sys2 = tf(sys2);
    end
  elseif ~islti(sys1) || ~islti(sys2)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end

  % Check feedback sign
  if (nargin == 3)
    sgn = varargin{3};
    if ~(sgn == 1 || sgn == -1)
      error('Nelson:control_system:invalidValue:feedbackSignSet11', 'The feedback sign must be set to +1 or -1.');
    end
  else
    sgn = -1;
  end

  % Check if there is a TF or SS model
  if (isa(sys1, 'ss'))
    sys2 = ss(sys2);
    lti.checkSampleTimeCompatibility(sys1, sys2);
    A1 = sys1.A; B1 = sys1.B; C1 = sys1.C; D1 = sys1.D;
    A2 = sys2.A; B2 = sys2.B; C2 = sys2.C; D2 = sys2.D;
    [ny1, nu1] = size(D1);
    [ny2, nu2] = size(D2);
    % sys2 sits in the feedback path: it takes the ny1 outputs of sys1 as
    % inputs and returns nu1 signals added, with the given sign, to the inputs
    if nu2 ~= ny1 || ny2 ~= nu1
      error('Nelson:control_system:dimagree:feedback', ...
        'The two models have incompatible dimensions for a feedback connection.');
    end
    % u = r + sgn * (C2 x2 + D2 y), y = C1 x1 + D1 u, x2' = A2 x2 + B2 y
    M = eye(ny1) - sgn * (D1 * D2);
    if rcond(M) < eps
      error('Nelson:control_system:feedback:notWellPosed', ...
        'The feedback connection is not well posed.');
    end
    Ky1 = M \ C1;
    Ky2 = M \ (sgn * (D1 * C2));
    Kyr = M \ D1;
    Ku1 = sgn * (D2 * Ky1);
    Ku2 = sgn * C2 + sgn * (D2 * Ky2);
    Kur = eye(nu1) + sgn * (D2 * Kyr);
    Ac = [A1 + B1 * Ku1, B1 * Ku2; B2 * Ky1, A2 + B2 * Ky2];
    Bc = [B1 * Kur; B2 * Kyr];
    Cc = [Ky1, Ky2];
    Dc = Kyr;
    model = ss(Ac, Bc, Cc, Dc, sys1.Ts);
  elseif isa(sys1, 'tf')
    sys2 = tf(sys2);
    Ts = lti.resolveSampleTime(sys1, sys2);
    num = conv(sys1.Numerator{1}, sys2.Denominator{1});
    den = conv(sys1.Denominator{1}, sys2.Denominator{1}) - sgn * conv(sys1.Numerator{1}, sys2.Numerator{1});
    model = tf(num, den, Ts);
  end
end
