%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function refreshdata(varargin)
  % refreshdata, refreshdata(h), refreshdata(h, workspace)
  % evaluates the XDataSource, YDataSource, ZDataSource, CDataSource and the other
  % data sources of the objects in h (the current figure by default) in the base
  % workspace or, with 'caller', in the workspace of the caller, and puts the values
  % in their data
  narginchk(0, 2);
  if nargin < 1
    h = gcf();
  else
    h = varargin{1};
  end
  workspace = 'base';
  if nargin > 1
    workspace = varargin{2};
    if ~((ischar(workspace) && isrow(workspace)) || isStringScalar(workspace)) || ...
        ~any(strcmpi(char(workspace), {'base', 'caller'}))
      error('Nelson:refreshdata:invalidWorkspace', ...
        'The workspace must be ''base'' or ''caller''.');
    end
    workspace = lower(char(workspace));
  end
  if ~all(isgraphics(h(:)))
    error('Nelson:refreshdata:invalidHandle', 'Valid graphics objects expected.');
  end
  [objects, names, sources] = dataSourcesOf(h);
  for k = 1:numel(objects)
    args = cell(1, 2 * numel(names{k}));
    for j = 1:numel(names{k})
      args{2 * j - 1} = dataPropertyOf(names{k}{j});
      args{2 * j} = evalin(workspace, sources{k}{j});
    end
    set(objects(k), args{:});
  end
end
%=============================================================================
function [objects, names, sources] = dataSourcesOf(h)
  % the objects with at least one data source, the names of those sources and the
  % expressions they hold
  candidates = findall(h, '-property', 'YDataSource');
  candidates = [candidates(:); findall(h, '-property', 'RDataSource')];
  sourceNames = {'XDataSource', 'YDataSource', 'ZDataSource', 'CDataSource', ...
    'UDataSource', 'VDataSource', 'WDataSource', 'SizeDataSource', ...
    'ThetaDataSource', 'RDataSource'};
  objects = gobjects(0);
  names = {};
  sources = {};
  seen = [];
  for k = 1:numel(candidates)
    object = candidates(k);
    number = nelson.graphics.internal.webGraphicsHandle(object, 'number');
    if any(seen == number)
      continue;
    end
    seen(end + 1) = number; %#ok<AGROW>
    used = {};
    expressions = {};
    for j = 1:numel(sourceNames)
      if isprop(object, sourceNames{j})
        expression = char(get(object, sourceNames{j}));
        if ~isempty(strtrim(expression))
          used{end + 1} = sourceNames{j}; %#ok<AGROW>
          expressions{end + 1} = expression; %#ok<AGROW>
        end
      end
    end
    if ~isempty(used)
      objects(end + 1) = object; %#ok<AGROW>
      names{end + 1} = used; %#ok<AGROW>
      sources{end + 1} = expressions; %#ok<AGROW>
    end
  end
end
%=============================================================================
function name = dataPropertyOf(sourceName)
  name = sourceName(1:end - numel('Source'));
end
%=============================================================================
