%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = hidden(varargin)
  % hidden on: a mesh hides the lines behind it; hidden off: they show through
  narginchk(0, 2);
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  if ~isempty(args) && ~ischar(args{1})
    ax = args{1};
    args = args(2:end);
    if ~(isscalar(ax) && (isgraphics(ax, 'axes')))
      error('Nelson:hidden:invalidAxes', 'First argument must be an axes.');
    end
  else
    if numel(args) > 1
      error('Nelson:narginchk:tooManyInputs', 'Too many input arguments.');
    end
    ax = gca();
  end
  background = [1 1 1];
  surfaces = findobj(ax, 'Type', 'surface');
  meshes = surfaces(arrayfun(@(s) isHiddenFaceColor(s.FaceColor, background), surfaces));
  if isempty(args)
    % toggles: on when some mesh shows the lines behind it
    state = 'off';
    if any(arrayfun(@(s) isequal(s.FaceColor, 'none'), meshes))
      state = 'on';
    end
  else
    state = lower(args{1});
    if ~any(strcmp(state, {'on', 'off'}))
      error('Nelson:hidden:invalidOption', 'Option must be ''on'' or ''off''.');
    end
  end
  for k = 1:numel(meshes)
    if strcmp(state, 'on')
      meshes(k).FaceColor = background;
    else
      meshes(k).FaceColor = 'none';
    end
  end
  if nargout == 1
    varargout{1} = state;
  end
end
%=============================================================================
function tf = isHiddenFaceColor(faceColor, background)
  % a mesh face is either transparent or painted with the background
  tf = (ischar(faceColor) && strcmp(faceColor, 'none')) ...
    || (isnumeric(faceColor) && isequal(faceColor, background));
end
%=============================================================================
