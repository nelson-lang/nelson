%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function obj = figureModeObject(fig, name, create)
  % The mode object of a figure stored under name, created by create(fig) the
  % first time it is asked for: one per figure, so its settings last.
  obj = [];
  if isappdata(fig, name)
    obj = getappdata(fig, name);
  end
  if isempty(obj) || ~isvalid(obj)
    obj = create(fig);
    setappdata(fig, name, obj);
  end
end
%=============================================================================
