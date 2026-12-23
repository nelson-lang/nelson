%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
classdef ClassdefPropertyReadBase
  properties
    Values = [1 2 3]
  end
  methods
    function count = end(obj, k, n)
      count = numel(obj.Values);
    end
    function varargout = subsref(obj, s)
      if strcmp(s(1).type, '.')
        error('Nelson:test:subsref', 'subsref called.');
      end
      varargout{1} = obj.Values(s(1).subs{1});
    end
    function res = second(obj)
      res = obj.Values(2);
    end
    function res = lastValue(obj)
      res = obj.Values(end);
    end
    function change(obj, value)
      obj.Values = value;
      assignin('caller', inputname(1), obj);
    end
  end
end
%=============================================================================
