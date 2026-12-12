%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = linkDataEnabled(f)
  % true when the charts of the figure are linked to the workspace
  tf = ~isempty(f) && isgraphics(f, 'figure') && isappdata(f, 'LinkDataTimer');
end
%=============================================================================
