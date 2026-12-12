%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [outstring, position] = textwrap(varargin)
  % outstring = textwrap(h, instring), textwrap(instring, columns),
  % textwrap(h, instring, columns), [outstring, position] = textwrap(...)
  narginchk(2, 3);
  nargoutchk(0, 2);
  [h, paragraphs, columns] = textwrapArguments(varargin);
  if isempty(columns)
    probe = measuringControl(h);
    available = controlPixelWidth(h) - 4 / 3;
    lines = {};
    for k = 1:numel(paragraphs)
      lines = [lines; wrapByWidth(paragraphs{k}, probe, available)]; %#ok<AGROW>
    end
    lines = cellfun(@deblank, lines, 'UniformOutput', false);
  else
    probe = [];
    lines = {};
    for k = 1:numel(paragraphs)
      lines = [lines; wrapByColumns(paragraphs{k}, columns)]; %#ok<AGROW>
    end
  end
  outstring = lines;
  if nargout > 1
    position = wrappedPosition(h, probe, lines, columns);
  end
  if ~isempty(probe)
    delete(probe);
  end
end
%=============================================================================
function [h, paragraphs, columns] = textwrapArguments(args)
  h = [];
  columns = [];
  first = args{1};
  if isscalar(first) && isgraphics(first, 'uicontrol')
    h = first;
    text = args{2};
    if numel(args) == 3
      columns = checkedColumns(args{3});
    end
  elseif iscell(first) || isstring(first)
    text = first;
    columns = checkedColumns(args{2});
  else
    error('Nelson:textwrap:invalidFirstInput', 'First input argument must be a uicontrol or a cell array.');
  end
  paragraphs = textParagraphs(text);
end
%=============================================================================
function columns = checkedColumns(columns)
  if ~(isnumeric(columns) && isscalar(columns) && columns >= 1)
    error('Nelson:textwrap:invalidColumns', 'The number of columns must be a positive integer.');
  end
  columns = floor(columns);
end
%=============================================================================
function paragraphs = textParagraphs(text)
  % a paragraph holding line breaks is several paragraphs
  if isstring(text) || ischar(text)
    text = cellstr(text);
  end
  if ~iscellstr(text)
    error('Nelson:textwrap:invalidText', 'The text must be a cell array of character vectors.');
  end
  paragraphs = {};
  for k = 1:numel(text)
    paragraphs = [paragraphs, strsplit(text{k}, newline, 'CollapseDelimiters', false)]; %#ok<AGROW>
  end
end
%=============================================================================
function lines = wrapByColumns(text, columns)
  % a line ends after its last space; a word longer than a line is cut
  lines = {};
  while numel(text) > columns
    cut = find(isspace(text(1:columns)), 1, 'last');
    if isempty(cut)
      cut = columns;
    end
    lines{end + 1, 1} = text(1:cut); %#ok<AGROW>
    text = withoutLeadingSpaces(text(cut + 1:end));
  end
  lines{end + 1, 1} = text;
end
%=============================================================================
function lines = wrapByWidth(text, probe, available)
  % words are added while the line fits the control
  lines = {};
  words = regexp(text, '\S+\s*', 'match');
  if isempty(words)
    lines = {text};
    return
  end
  current = '';
  for k = 1:numel(words)
    candidate = [current, words{k}];
    if isempty(current) || textWidth(probe, deblank(candidate)) <= available
      current = candidate;
    else
      lines{end + 1, 1} = current; %#ok<AGROW>
      current = words{k};
    end
    while textWidth(probe, deblank(current)) > available && numel(deblank(current)) > 1
      [head, current] = splitLongWord(probe, current, available);
      lines{end + 1, 1} = head; %#ok<AGROW>
    end
  end
  lines{end + 1, 1} = current;
end
%=============================================================================
function [head, tail] = splitLongWord(probe, word, available)
  n = 1;
  while n < numel(word) && textWidth(probe, word(1:n + 1)) <= available
    n = n + 1;
  end
  head = word(1:n);
  tail = word(n + 1:end);
end
%=============================================================================
function text = withoutLeadingSpaces(text)
  first = find(~isspace(text), 1);
  if isempty(first)
    text = '';
  else
    text = text(first:end);
  end
end
%=============================================================================
function probe = measuringControl(h)
  % an invisible copy of the control font measures the lines
  probe = uicontrol(ancestor(h, 'figure'), 'Style', 'text', 'Visible', 'off', 'Units', 'pixels', ...
    'FontUnits', h.FontUnits, 'FontName', h.FontName, 'FontSize', h.FontSize, ...
    'FontWeight', h.FontWeight, 'FontAngle', h.FontAngle);
end
%=============================================================================
function width = textWidth(probe, text)
  probe.String = text;
  extent = probe.Extent;
  width = extent(3);
end
%=============================================================================
function width = controlPixelWidth(h)
  pixels = pixelPosition(h);
  width = pixels(3);
end
%=============================================================================
function pixels = pixelPosition(h)
  units = h.Units;
  h.Units = 'pixels';
  pixels = h.Position;
  h.Units = units;
end
%=============================================================================
function position = wrappedPosition(h, probe, lines, columns)
  % the control position, its width less the inner margin, and the height of the lines
  if isempty(h)
    position = [];
    return
  end
  ownProbe = isempty(probe);
  if ownProbe
    probe = measuringControl(h);
  end
  pixels = pixelPosition(h);
  probe.String = lines;
  extent = probe.Extent;
  width = pixels(3) - 4 / 3;
  if ~isempty(columns)
    width = extent(3);
  end
  set(probe, 'Units', 'pixels', 'Position', [pixels(1:2), width, extent(4)]);
  probe.Units = h.Units;
  position = probe.Position;
  if ownProbe
    delete(probe);
  end
end
%=============================================================================
