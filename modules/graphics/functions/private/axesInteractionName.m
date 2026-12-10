%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function name = axesInteractionName(kind)
  % the name an interaction displays under
  kinds = {'pan', 'rulerpan', 'zoom', 'regionzoom', 'rotate', 'datatip', 'edit'};
  names = {'PanInteraction', 'RulerPanInteraction', 'ZoomInteraction', ...
    'RegionZoomInteraction', 'RotateInteraction', 'DataTipInteraction', 'EditInteraction'};
  name = names{strcmp(kind, kinds)};
end
%=============================================================================
