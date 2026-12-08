%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Names of the categories the axis shows along axisName.
function names = rulerCategoryNames(ax, axisName)
  ruler = ax.([axisName, 'Axis']);
  names = reshape(cellstr(ruler(1).Categories), 1, []);
end
%=============================================================================
