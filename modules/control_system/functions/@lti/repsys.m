%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = repsys(sys, copies)
  % sys = repsys(sys, [m, n]) repeats the channels
  % sys = repsys(sys, [m, n, n1, n2, ...]) repeats the channels and the model array
  narginchk(2, 2);
  nargoutchk(0, 1);
  if ~isnumeric(copies) || any(copies(:) < 1) || any(copies(:) ~= fix(copies(:)))
    error('Nelson:control_system:invalidCopies', '%s expected.', 'Positive integers');
  end
  if isscalar(copies)
    copies = [copies, copies];
  end
  if prod(copies(1:2)) > 1
    row = repmat({sys}, 1, copies(2));
    row = horzcat(row{:});
    rows = repmat({row}, 1, copies(1));
    sys = vertcat(rows{:});
  end
  if numel(copies) > 2
    sys = lti.arrayOfModels(repmat(lti.modelList(sys), [copies(3:end), 1]));
  end
end
%=============================================================================
