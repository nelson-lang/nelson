%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [value, labels] = categoricalAxisCodes(parent, value, dimension)
  % A categorical value is drawn at the codes of its categories on a categorical
  % ruler. With hold on, an axes already categorical along the dimension keeps
  % its categories and new ones are appended after them. labels is empty when
  % value is not categorical.
  labels = {};
  if ~iscategorical(value)
    return
  end
  labels = categories(value);
  labels = labels(:).';
  ax = parent;
  if ~isgraphics(ax, 'axes')
    ax = ancestor(parent, 'axes');
  end
  if ~isempty(ax) && ishold(ax)
    limits = get(ax, [upper(dimension), 'Lim']);
    if iscategorical(limits)
      existing = categories(limits);
      existing = existing(:).';
      labels = [existing, labels(~ismember(labels, existing))];
    end
  end
  names = cellstr(value);
  [found, codes] = ismember(names, labels);
  codes = double(codes);
  codes(~found) = NaN;
  value = reshape(codes, size(value));
end
%=============================================================================
