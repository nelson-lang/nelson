%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ret = convertDataType(type, data, isValue)
  if isa(data, type)
    ret = data;
    return;
  end
  if strcmp(type, '')
    ret = data;
    return;
  end
  isRefused = strcmp(type, 'cell') || strcmp(type, 'struct') || (ischar(data) && strcmp(type, 'categorical'));
  if isRefused && nargin > 2 && isValue
    error('Nelson:dictionary:invalidValueClass', ...
      'Cannot store a ''%s'' value in a dictionary whose values are ''%s''.', class(data), type);
  end
  if isRefused
    msg = sprintf("Unable to use '%s' as key for dictionary with '%s' key type.", class(data), type);
    error('Nelson:dictionary:CannotSliceKeys', msg);
  end
  if strcmp(type, 'cell') && isnumeric(data)
    ret = num2str(data);
    return
  end
  if ischar(data) && strcmp(type, 'logical')
    data = double(data);
  end
  ret = feval(type, data);
end
%=============================================================================
