%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = isprop(sys, propertyName)
  % one value for each channel of the model
  if ~ischar(propertyName)
    error('Nelson:control_system:wrongType', 'Wrong type for argument #%d: %s expected.', 2, 'string');
  end
  count = [size(sys, 1), size(sys, 2)];
  if all(count > 1) || lti.isModelArray(sys)
    error('Nelson:control_system:mimoSubscripts', ...
      'Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.');
  end
  tf = repmat(any(strcmp(lti.propertyNames(class(sys), true), propertyName)), max(count, 1));
end
%=============================================================================
