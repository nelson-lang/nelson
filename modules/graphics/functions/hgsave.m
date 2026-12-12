%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function hgsave(varargin)
  % Saves graphics objects to a FIG file, as savefig does for figures; objects other
  % than figures are stored in a hidden figure that hgload leaves out.
  narginchk(1, 3);
  nargoutchk(0, 0);
  warning('Nelson:hgsave:deprecated', 'hgsave will be removed in a future version. Use savefig instead.');
  if nargin == 1
    handles = gcf();
    filename = varargin{1};
  else
    handles = varargin{1};
    filename = varargin{2};
  end
  if nargin == 3
    checkOption(varargin{3});
  end
  handles = checkHandles(handles);
  if all(isgraphics(handles, 'figure'))
    savefig(handles, filename);
    return
  end
  holder = figure('Visible', 'off', 'HandleVisibility', 'off', 'MenuBar', 'none', ...
    'Tag', 'nelson.hgsave.objects');
  cleanup = onCleanup(@() delete(holder));
  copyobj(handles, holder);
  savefig(holder, filename);
end
%=============================================================================
function checkOption(value)
  value = convertStringsToChars(value);
  if ~ischar(value) || ~any(strcmpi(value, {'all', '-v6', '-v7', '-v7.3'}))
    error('Nelson:hgsave:invalidOption', 'Invalid option.');
  end
end
%=============================================================================
function handles = checkHandles(handles)
  if isempty(handles) || ~all(isgraphics(handles(:)))
    error('Nelson:hgsave:invalidHandle', 'Valid graphics objects expected.');
  end
  handles = handles(:).';
  figures = isgraphics(handles, 'figure');
  if any(figures) && ~all(figures)
    error('Nelson:hgsave:mixedHandles', 'Figures and other graphics objects cannot be saved together.');
  end
  if any(isgraphics(handles, 'root'))
    error('Nelson:hgsave:invalidHandle', 'Valid graphics objects expected.');
  end
end
%=============================================================================
