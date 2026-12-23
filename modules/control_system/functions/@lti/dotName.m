%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function name = dotName(sys, name)
  % property designated by sys.name, which can be shortened
  isExpandedForm = isa(sys, 'zpk') && any(strcmp(name, {'Numerator', 'Denominator'}));
  if any(strcmp(lti.propertyNames(class(sys), true), name)) || isExpandedForm
    return
  end
  isMatch = strncmpi(lti.propertyNames(class(sys), true), name, length(name));
  if sum(isMatch) == 0
    error('Nelson:control_system:unknownProperty', ...
      'No property of the class ''%s'' matches the identifier ''%s''.', class(sys), name);
  end
  name = lti.resolvePropertyName(name, lti.propertyNames(class(sys), true));
end
%=============================================================================
