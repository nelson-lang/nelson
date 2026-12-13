%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [props, isChanged] = tableVertcatTableProperties(props, propsB)
  % Description, UserData and dimension names of [A; B], props and propsB
  % being the properties of A and B: the ones of A, unless A leaves them
  % empty or default and B sets them.
  % the values of B are read first: they are most often unset
  isChanged = false;
  value = propsB.Description;
  if ~isempty(value)
    valueA = props.Description;
    if isempty(valueA)
      props.Description = value;
      isChanged = true;
    end
  end
  value = propsB.UserData;
  if ~isempty(value)
    valueA = props.UserData;
    if isempty(valueA)
      props.UserData = value;
      isChanged = true;
    end
  end
  value = propsB.DimensionNames;
  if ~(strcmp(value{1}, 'Row') && strcmp(value{2}, 'Variables'))
    valueA = props.DimensionNames;
    if strcmp(valueA{1}, 'Row') && strcmp(valueA{2}, 'Variables')
      props.DimensionNames = value;
      isChanged = true;
    end
  end
end
%=============================================================================
