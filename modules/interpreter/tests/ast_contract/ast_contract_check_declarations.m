%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
function count = ast_contract_check_declarations(document, source)
  count = visit(document.root, unicode2native(source, 'UTF-8'));
end

function count = visit(value, bytes)
  count = 0;
  if isstruct(value)
    for n = 1:numel(value)
      item = value(n);
      if isfield(item, 'sourceBlock') && isfield(item, 'sourceLine')
        count = count + 1;
        span = item.span;
        assert(strcmp(span.precision, 'exact'), 'Missing declaration span.');
        first = double(span.startByte) + 1;
        last = double(span.endByte);
        assert(first >= 1 && last <= numel(bytes) && first <= last + 1, ...
          'Invalid declaration span.');
        fragment = strtrim(char(bytes(first:last)));
        assert(startsWith(fragment, item.name), 'Declaration span misses name.');
        assert(span.startLine == item.sourceLine, 'Declaration line mismatch.');
      end
      fields = fieldnames(item);
      for k = 1:numel(fields)
        count = count + visit(item.(fields{k}), bytes);
      end
    end
  elseif iscell(value)
    for k = 1:numel(value)
      count = count + visit(value{k}, bytes);
    end
  end
end
