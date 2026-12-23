%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = get(sys, name)
  % value = get(sys, name)
  % values = get(sys)
  if nargin == 2
    name = lti.resolvePropertyName(name, lti.propertyNames(class(sys), true));
    if lti.isModelArray(sys)
      varargout{1} = lti.arrayProperty(sys, name);
    else
      varargout{1} = sys.(name);
    end
    return
  end
  values = struct(sys);
  if nargout == 0
    disp(values);
  else
    varargout{1} = values;
  end
end
%=============================================================================
