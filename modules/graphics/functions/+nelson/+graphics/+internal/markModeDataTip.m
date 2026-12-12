%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function markModeDataTip(tip)
  % The tip belongs to the data cursor mode: with the DisplayStyle 'window' of the
  % mode, it is the one cursor of the figure, the panel reads it.
  set(tip, 'ModeTip_Hidden', 'on');
  f = ancestor(tip, 'figure');
  if ~isappdata(f, 'DataCursorObject')
    return;
  end
  manager = getappdata(f, 'DataCursorObject');
  if isempty(manager) || ~isvalid(manager) || ~strcmp(manager.DisplayStyle, 'window')
    return;
  end
  others = findall(f, 'Type', 'datatip', 'ModeTip_Hidden', 'on');
  for k = 1:numel(others)
    if ~(others(k) == tip)
      delete(others(k));
    end
  end
end
%=============================================================================
