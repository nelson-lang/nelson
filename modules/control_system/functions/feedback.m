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
  % Computes the closed loop of two models
  % model = feedback(sys1, sys2)
  % model = feedback(sys1, sys2, sign)
  % model = feedback(sys1, sys2, feedin, feedout)
  % model = feedback(sys1, sys2, feedin, feedout, sign)
  if lti.isModelArray(varargin{:})
    model = lti.mapModels(@feedback, varargin{:});
    return
  end
  narginchk(2, 5);
  nargoutchk(0, 1);
  sys1 = varargin{1};
  sys2 = varargin{2};
  if ~islti(sys1) && ~islti(sys2)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  sgn = -1;
  if nargin == 3 || nargin == 5
    sgn = varargin{end};
    if ~(isequal(sgn, 1) || isequal(sgn, -1))
      error('Nelson:control_system:invalidValue:feedbackSignSet11', 'The feedback sign must be set to +1 or -1.');
    end
  end
  if nargin >= 4
    inputSelection = eye(size(sys1, 2));
    outputSelection = eye(size(sys1, 1));
    sys2 = inputSelection(:, varargin{3}) * sys2 * outputSelection(varargin{4}, :);
  end
  model = lti.closeLoop(sys1, sys2, sgn);
end
%=============================================================================
