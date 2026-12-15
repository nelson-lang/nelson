%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
% SPDX-License-Identifier: LGPL-3.0-or-later
%=============================================================================
function ast_contract_check_tree(document)
  [~, ~] = visit(document.root, [], [], 0);
end

function [seen, previous] = visit(value, parentSpan, seen, previous)
  if isstruct(value)
    for n = 1:numel(value)
      item = value(n);
      nextParent = parentSpan;
      if isfield(item, 'kind') && isfield(item, 'id') && isfield(item, 'span')
        id = double(item.id);
        assert(id > previous && ~ismember(id, seen), 'Duplicate or unordered node ID.');
        seen(end + 1) = id;
        previous = id;
        span = item.span;
        if strcmp(span.precision, 'exact')
          assert(span.startByte <= span.endByte, 'Reversed node span.');
          if ~isempty(parentSpan) && strcmp(parentSpan.precision, 'exact')
            assert(parentSpan.startByte <= span.startByte && ...
              span.endByte <= parentSpan.endByte, 'Node span outside parent.');
          end
          nextParent = span;
        end
      end
      fields = fieldnames(item);
      for k = 1:numel(fields)
        [seen, previous] = visit(item.(fields{k}), nextParent, seen, previous);
      end
    end
  elseif iscell(value)
    for k = 1:numel(value)
      [seen, previous] = visit(value{k}, parentSpan, seen, previous);
    end
  end
end
