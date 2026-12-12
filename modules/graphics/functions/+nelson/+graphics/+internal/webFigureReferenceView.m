%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function webFigureReferenceView(ax, action)
  reference = nelson.graphics.internal.webFigureReference(ax, strcmp(action, 'reference'));
  if ~strcmp(action, 'restore')
    return;
  end
  % Restore orientation first, then values and finally their saved auto/manual modes.
  set(ax, 'View', reference.View);
  names = fieldnames(reference);
  for modes = [false true]
    for k = 1:numel(names)
      name = names{k};
      if ~strcmp(name, 'View') && endsWith(name, 'Mode') == modes
        if modes || ~isAutoCamera(reference, name)
          set(ax, name, reference.(name));
        end
      end
    end
  end
  % InteractionOptions: restored limits and view given by the user win
  try
    options = get(ax, 'InteractionOptions');
  catch
    return;
  end
  for dimension = 'XYZ'
    limits = options.(['Restored' dimension 'Limits']);
    if limits(2) > limits(1)
      set(ax, [dimension 'Lim'], limits);
    end
  end
  if any(options.RestoredView ~= 0)
    view(ax, options.RestoredView);
  end
end
%=============================================================================
function tf = isAutoCamera(reference, name)
  % A camera property left automatic follows the view and the limits restored: posing
  % its value would derive the view from the camera of the moment.
  tf = startsWith(name, 'Camera') && isfield(reference, [name 'Mode']) ...
    && strcmp(reference.([name 'Mode']), 'auto');
end
%=============================================================================
