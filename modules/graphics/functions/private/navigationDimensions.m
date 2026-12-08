%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dimensions = navigationDimensions(ax)
  % InteractionOptions.LimitsDimensions of an axes: the dimensions a pan or a zoom
  % changes ('xyz' for an axes without these options)
  dimensions = 'xyz';
  try
    options = get(ax, 'InteractionOptions');
    dimensions = lower(char(options.LimitsDimensions));
  catch
    % an axes without these options navigates freely
  end
end
%=============================================================================
