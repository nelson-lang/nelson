%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [h, oldValues] = hgload(filename, properties, varargin)
  % Loads the graphics objects of a FIG file. Objects saved by hgsave without their
  % figure come back in a new figure; properties, when given, are set on each object
  % loaded and their former values returned.
  narginchk(1, 3);
  nargoutchk(0, 2);
  if nargin < 2
    properties = struct([]);
  end
  checkArguments(properties, varargin);
  h = loadedObjects(openfig(filename, 'auto'));
  oldValues = applyProperties(h, properties);
end
%=============================================================================
function checkArguments(properties, options)
  if ~isstruct(properties) || numel(properties) > 1
    error('Nelson:hgload:invalidProperties', 'Structure of property values expected.');
  end
  if ~isempty(options)
    flag = convertStringsToChars(options{1});
    if ~ischar(flag) || ~strcmpi(flag, 'all')
      error('Nelson:hgload:invalidOption', 'Invalid option.');
    end
  end
end
%=============================================================================
function h = loadedObjects(figures)
  % a figure that holds objects saved alone gives them back in a new figure
  h = [];
  for k = 1:numel(figures)
    if strcmp(figures(k).Tag, 'nelson.hgsave.objects')
      holder = figures(k);
      target = figure('Visible', holder.Visible);
      moved = copyobj(flipud(allchild(holder)), target);
      delete(holder);
      h = [h, moved(:).'];
    else
      h = [h, figures(k)];
    end
  end
end
%=============================================================================
function oldValues = applyProperties(h, properties)
  oldValues = cell(1, numel(h));
  names = fieldnames(properties);
  for k = 1:numel(h)
    previous = struct();
    for j = 1:numel(names)
      previous.(names{j}) = get(h(k), names{j});
      set(h(k), names{j}, properties.(names{j}));
    end
    oldValues{k} = previous;
  end
end
%=============================================================================
