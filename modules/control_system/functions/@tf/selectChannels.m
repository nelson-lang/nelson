%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = selectChannels(sys, outputs, inputs)
  terms = channelTerms(sys);
  selected = tf.fromTerms(terms(outputs, inputs), sys.TsValue);
  sys.NumeratorValue = selected.NumeratorValue;
  sys.DenominatorValue = selected.DenominatorValue;
end
%=============================================================================
