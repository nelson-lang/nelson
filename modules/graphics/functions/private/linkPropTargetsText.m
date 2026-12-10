%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function text = linkPropTargetsText(targets)
  % [1x2 Axes]: the size and the type shared by the targets, else Graphics
  kind = 'Graphics';
  if ~isempty(targets)
    types = unique(get(targets, 'Type'));
    if ischar(types) || isscalar(types)
      kind = char(types);
      kind = [upper(kind(1)), kind(2:end)];
    end
  end
  text = sprintf('[%d%s%d %s]', size(targets, 1), char(215), size(targets, 2), kind);
end
%=============================================================================
