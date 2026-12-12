%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = isOptionName(value, names)
  % Internal: true when value is the text of one of the option names.
  if isstring(value) && isscalar(value)
    value = char(value);
  end
  tf = ischar(value) && any(strcmpi(names, value));
end
%=============================================================================
