%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function resetAxesTextObjects(ax)
  % Deletes title, subtitle, labels and secondary labels; the axes recreates them with default
  % values. Every handle is read before any is deleted: after a deletion, the next read of
  % the axes or of a ruler brings the axes up to date again.
  labels = {};
  rulers = {'XAxis', 'YAxis', 'ZAxis'};
  for k = 1:numel(rulers)
    if isprop(ax, rulers{k})
      labels = [labels, secondaryLabels(get(ax, rulers{k}))];
    end
  end
  names = {'Title', 'Subtitle', 'XLabel', 'YLabel', 'ZLabel'};
  for k = 1:numel(names)
    if isprop(ax, names{k})
      labels{end + 1} = get(ax, names{k});
    end
  end
  for k = 1:numel(labels)
    deleteValid(labels{k});
  end
end
%=============================================================================
function labels = secondaryLabels(rulers)
  labels = {};
  for r = 1:numel(rulers)
    if isprop(rulers(r), 'SecondaryLabel')
      labels{end + 1} = rulers(r).SecondaryLabel;
    end
  end
end
%=============================================================================
function deleteValid(h)
  if ~isempty(h) && isvalid(h)
    delete(h);
  end
end
%=============================================================================
