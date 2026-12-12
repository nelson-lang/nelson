%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% The full property model of one graphics object for the property inspector,
% built by the engine: kinds, display texts, values and choices of every
% visible property. Large or structured values are summarised, never shipped.
%=============================================================================
function model = graphicsInspectorModel(object)
  model = nelson.graphics.internal.inspectorModel(object);
end
%=============================================================================
