%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function closereq()
  % the default CloseRequestFcn: deletes the figure being closed, hidden handle or not
  narginchk(0, 0);
  nargoutchk(0, 0);
  fig = gcbf();
  if isempty(fig)
    % the current figure, even with a hidden handle
    shown = get(groot, 'ShowHiddenHandles');
    set(groot, 'ShowHiddenHandles', 'on');
    fig = get(groot, 'CurrentFigure');
    set(groot, 'ShowHiddenHandles', shown);
  end
  if ~isempty(fig) && isgraphics(fig)
    delete(fig);
  end
end
%=============================================================================
