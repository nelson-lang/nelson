%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function web_figure_mode(f, tool)
  % The exploration mode of a figure, set from the tool its page picked. The
  % inspection tool ends the other modes but keeps data cursor mode, whose
  % clicks it shares. 'zoom' zooms in, 'zoomout' zooms out.
  current = nelson.graphics.internal.interactionMode(f);
  if strcmp(current.Mode, 'plotedit') && ~strcmp(tool, 'edit')
    % leaving plot edit takes its selection away
    plotedit(f, 'off');
  end
  if any(strcmp(tool, {'zoom', 'zoomout'}))
    zoomMode(f, tool);
  elseif any(strcmp(tool, {'pan', 'rotate', 'brush'}))
    nelson.graphics.internal.interactionMode(f, tool, 'on');
  elseif strcmp(tool, 'edit')
    plotedit(f, 'on');
  elseif strcmp(tool, 'inspect')
    endMode(f, current.Mode);
  else
    error('Nelson:graphics:unknownFigureTool', 'Unknown figure tool.');
  end
end
%=============================================================================
function endMode(f, mode)
  if any(strcmp(mode, {'zoom', 'pan', 'rotate', 'brush'}))
    nelson.graphics.internal.interactionMode(f, mode, 'off');
  end
end
%=============================================================================
function zoomMode(f, tool)
  directions = struct('zoom', 'in', 'zoomout', 'out');
  nelson.graphics.internal.interactionMode(f, 'ZoomDirection', directions.(tool));
  nelson.graphics.internal.interactionMode(f, 'zoom', 'on');
end
%=============================================================================
