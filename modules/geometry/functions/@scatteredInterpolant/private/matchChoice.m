%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [name, status] = matchChoice(value, choices)
  % the value as a character vector; status is 0 when it is one of the choices, compared
  % with case, 1 when it is not text and 2 when it is another text
  name = value;
  if isa(name, 'string') && isscalar(name)
    name = char(name);
  end
  status = 0;
  if ~ischar(name)
    status = 1;
  elseif ~isrow(name) || ~any(strcmp(name, choices))
    status = 2;
  end
end
%=============================================================================
