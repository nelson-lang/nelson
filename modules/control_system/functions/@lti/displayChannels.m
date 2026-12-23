%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function displayChannels(sys, numerators, denominators)
  % numerators and denominators: one text per channel, denominator '1' when there is none
  delays = lti.channelDelays(sys);
  [outputCount, inputCount] = size(sys);
  for j = 1:inputCount
    title = channelTitle(sys, j);
    if ~isempty(title)
      disp(['  ', title]);
    end
    for i = 1:outputCount
      start = '  ';
      if outputCount > 1
        start = ['   ', rowTitle(sys, i), ':  '];
      end
      displayChannel(start, delayText(sys, delays(i, j)), numerators{i, j}, denominators{i, j}, isa(sys, 'tf'));
      lti.displaySeparator();
    end
  end
end
%=============================================================================
function displayChannel(start, delay, numerator, denominator, isPolynomial)
  if strcmp(numerator, '0')
    disp([start, '0']);
  elseif strcmp(denominator, '1')
    if ~isempty(delay) && isPolynomial
      numerator = ['(', numerator, ')'];
    end
    disp([start, delay, numerator]);
  else
    width = max(length(numerator), length(denominator));
    margin = repmat(' ', 1, length(start) + length(delay));
    disp([margin, centered(numerator, width)]);
    disp([start, delay, repmat('-', 1, width)]);
    disp([margin, centered(denominator, width)]);
  end
end
%=============================================================================
function txt = centered(txt, width)
  txt = [repmat(' ', 1, floor((width - length(txt)) / 2)), txt];
end
%=============================================================================
function txt = rowTitle(sys, index)
  names = sys.OutputNameValue;
  if index <= numel(names) && ~isempty(names{index})
    txt = names{index};
  else
    txt = int2str(index);
  end
end
%=============================================================================
