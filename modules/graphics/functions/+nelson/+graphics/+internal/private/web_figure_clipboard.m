%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function result = web_figure_clipboard(operation, entries)
  % The clipboard of plot edit, shared by the figures: 'set' keeps the records of
  % copied objects, each with where it pastes ('axes' or 'figure'); 'get' returns
  % them, an empty cell when nothing was copied.
  persistent kept
  if isempty(kept)
    kept = {};
  end
  if strcmp(operation, 'set')
    kept = entries;
  end
  result = kept;
end
