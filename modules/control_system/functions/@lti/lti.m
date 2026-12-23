%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% lti is the shared base class for the tf, ss and zpk model classes.
% It hosts the common properties and operators; it is never instantiated directly.
classdef lti
  properties
    UserData = []
  end

  properties (Dependent)
    InputDelay
    OutputDelay
    InputName
    InputUnit
    InputGroup
    OutputName
    OutputUnit
    OutputGroup
    Notes
    Name
    Ts
    TimeUnit
    SamplingGrid
  end

  properties (Hidden)
    InputDelayValue = 0
    OutputDelayValue = 0
    InputNameValue = {}
    InputUnitValue = {}
    InputGroupValue = []
    OutputNameValue = {}
    OutputUnitValue = {}
    OutputGroupValue = []
    NotesValue = []
    NameValue = ''
    TsValue = 0
    TimeUnitValue = 'seconds'
    SamplingGridValue = []
    ModelsValue = {}
  end

  methods
    function value = get.InputDelay(obj)
      value = lti.expandDelay(obj.InputDelayValue, [size(obj, 2), 1]);
    end

    function obj = set.InputDelay(obj, value)
      obj.InputDelayValue = lti.validateDelay(value, [size(obj, 2), 1], obj.TsValue);
    end

    function value = get.OutputDelay(obj)
      value = lti.expandDelay(obj.OutputDelayValue, [size(obj, 1), 1]);
    end

    function obj = set.OutputDelay(obj, value)
      obj.OutputDelayValue = lti.validateDelay(value, [size(obj, 1), 1], obj.TsValue);
    end

    function value = get.InputName(obj)
      value = lti.channelText(obj, 'InputName', obj.InputNameValue);
    end

    function obj = set.InputName(obj, value)
      obj.InputNameValue = lti.validateChannelText(obj, 'InputName', value);
    end

    function value = get.InputUnit(obj)
      value = lti.channelText(obj, 'InputUnit', obj.InputUnitValue);
    end

    function obj = set.InputUnit(obj, value)
      obj.InputUnitValue = lti.validateChannelText(obj, 'InputUnit', value);
    end

    function value = get.InputGroup(obj)
      value = lti.structOrEmpty(obj.InputGroupValue);
    end

    function obj = set.InputGroup(obj, value)
      obj.InputGroupValue = lti.validateGroup(value, size(obj, 2));
    end

    function value = get.OutputName(obj)
      value = lti.channelText(obj, 'OutputName', obj.OutputNameValue);
    end

    function obj = set.OutputName(obj, value)
      obj.OutputNameValue = lti.validateChannelText(obj, 'OutputName', value);
    end

    function value = get.OutputUnit(obj)
      value = lti.channelText(obj, 'OutputUnit', obj.OutputUnitValue);
    end

    function obj = set.OutputUnit(obj, value)
      obj.OutputUnitValue = lti.validateChannelText(obj, 'OutputUnit', value);
    end

    function value = get.OutputGroup(obj)
      value = lti.structOrEmpty(obj.OutputGroupValue);
    end

    function obj = set.OutputGroup(obj, value)
      obj.OutputGroupValue = lti.validateGroup(value, size(obj, 1));
    end

    function value = get.Notes(obj)
      value = obj.NotesValue;
      if isempty(value)
        value = strings(0, 1);
      end
    end

    function obj = set.Notes(obj, value)
      obj.NotesValue = lti.validateNotes(value);
    end

    function value = get.Name(obj)
      value = obj.NameValue;
    end

    function obj = set.Name(obj, value)
      if isempty(value)
        value = '';
      else
        value = lti.validateTextScalar('Name', value);
      end
      obj.NameValue = value;
    end

    function value = get.Ts(obj)
      value = obj.TsValue;
    end

    function obj = set.Ts(obj, value)
      value = lti.validateSampleTime(value);
      lti.validateDelay(obj.InputDelayValue, [], value);
      lti.validateDelay(obj.OutputDelayValue, [], value);
      if isa(obj, 'ss')
        lti.validateDelay(obj.InternalDelayValue, [], value);
      else
        lti.validateDelay(obj.IODelayValue, [], value);
        variable = lti.variableForSampleTime(obj.VariableValue, value);
        if ~strcmp(variable, obj.VariableValue) && ~any(strcmp(obj.VariableValue, {'s', 'z'})) && ~isstatic(obj)
          error('Nelson:control_system:invalidVariable:sampleTime', ...
            'The variable ''%s'' does not match this sample time.', obj.VariableValue);
        end
        obj.VariableValue = variable;
      end
      obj.TsValue = value;
    end

    function value = get.TimeUnit(obj)
      value = obj.TimeUnitValue;
    end

    function obj = set.TimeUnit(obj, value)
      obj.TimeUnitValue = lti.validateTimeUnit(value);
    end

    function value = get.SamplingGrid(obj)
      value = lti.structOrEmpty(obj.SamplingGridValue);
    end

    function obj = set.SamplingGrid(obj, value)
      obj.SamplingGridValue = lti.validateSamplingGrid(value);
    end

    function st = struct(obj)
      st = builtin('struct');
      names = lti.propertyNames(class(obj));
      for k = 1:length(names)
        st.(names{k}) = obj.(names{k});
      end
    end

    sys = append(varargin)
    sys = blkdiag(varargin)
    sys = conj(sys)
    sys = ctranspose(sys)
    index = end(sys, position, count)
    H = evalfr(sys, x)
    names = fieldnames(sys)
    varargout = get(sys, name)
    sys = horzcat(varargin)
    sys = inv(sys)
    len = length(sys)
    tf = isempty(sys)
    tf = isprop(sys, propertyName)
    [res, sys] = isproper(sys, option)
    res = isreal(sys)
    sys = minus(left, right)
    sys = mldivide(left, right)
    sys = mpower(sys, n)
    sys = mrdivide(left, right)
    sys = mtimes(left, right)
    res = isstable(sys, option)
    res = isstatic(sys)
    txt = delayText(sys, delay)
    count = nmodels(sys)
    count = numel(sys)
    count = order(sys)
    sys = plus(left, right)
    varargout = properties(sys)
    varargout = set(sys, varargin)
    varargout = subsasgn(sys, s, value)
    varargout = subsref(sys, s)
    sys = times(left, right)
    sys = transpose(sys)
    sys = uminus(sys)
    sys = uplus(sys)
    sys = vertcat(varargin)
  end

  methods (Hidden)
    obj = applyPropertyPairs(obj, args)
    txt = channelTitle(sys, index)
    disp(sys)
    txt = propertiesText(sys)
    displayChannels(sys, numerators, denominators)
    displayFooter(sys, continuousText, discreteText)
    displayModelProperties(sys, plainFallback)
    name = dotName(sys, name)
    sys = joinMetadata(sys, left, right, operation)
    variable = mergeTfVariable(left, right)
    timeUnit = mergeTimeUnit(left, right)
  end

  methods (Static, Hidden)
    displayHeader(name)
    displaySeparator()
    txt = numberText(value, precision)
    [numerator, denominator] = alignCoefficients(numerator, denominator, variable)
    [outputs, inputs] = channelIndices(sys, subs)
    count = channelCount(sys, name)
    index = channelsFromNames(wanted, names, groups)
    value = channelText(sys, name, value)
    checkSampleTimeCompatibility(left, right)
    sys = clearDescription(sys)
    sys = closeLoop(left, right, sgn)
    sys = delaysAsPoles(sys)
    out = copyModelMetadata(out, in)
    value = expandDelay(value, count)
    groups = groupFields(groups)
    tf = hasChannelDelay(sys)
    terms = invertTerms(terms)
    tf = isDeletionValue(value)
    [inputDelay, outputDelay, ioDelay, isCommon] = joinChannelDelays(left, right, operation)
    [inputDelay, outputDelay, leftRest, rightRest] = joinDelays(left, right, operation)
    sys = joinModels(left, right, operation)
    terms = joinTerms(left, right, operation, rules)
    sys = keepChannelMetadata(sys, outputs, inputs)
    value = mergeCellMetadata(left, leftCount, right, rightCount, mode)
    groups = mergeGroups(left, leftCount, right, mode)
    [leftIn, leftOut, rightIn, rightOut] = moveGainDelay(left, leftIn, leftOut, right, rightIn, rightOut)
    props = propertyNames(className, isHiddenIncluded)
    sys = undefinedQuotient(sys)
    res = isModelArray(varargin)
    models = modelList(sys)
    sys = randomModel(args, Ts)
    sys = arrayOfModels(models)
    value = mapModels(fcn, varargin)
    values = mapOutputs(outputCount, fcn, args)
    res = joinPages(pages, sz)
    res = collectModels(sys, fcn)
    plotModels(fcn, outputCount, args)
    sys = arrayFromPages(className, args)
    value = pageOf(value, k)
    value = arrayProperty(sys, name)
    sys = setArrayProperty(sys, name, value)
    sys = selectModels(sys, subs)
    sys = assignModels(sys, subs, value)
    values = arraySize(sys, outputCount, position)
    [method, w0, options] = conversionMethod(args, isDiscretization)
    [num, den] = fitDiscreteTerm(model, Ts, order)
    [num, den, rest] = fractionalDelay(samples, order)
    [z, p, k] = matchedTerm(z, p, k, Ts, isDiscretization)
    sys = undelayed(sys)
    [outputs, inputs] = remainingChannels(sys, subs)
    name = resolvePropertyName(value, supported)
    Ts = resolveSampleTime(left, right)
    [A, B, C, D, E] = realizeChannels(sys)
    [A, B, C, D] = realizeFactors(z, p, k)
    [inputDelay, outputDelay, rest] = splitDelay(total)
    value = structOrEmpty(value)
    [left, right] = toCommonModel(left, right)
    total = channelDelays(sys)
    value = validateChannelText(sys, name, value)
    value = validateDelay(value, count, Ts)
    value = validateGroup(value, count)
    value = validateNotes(value)
    value = validateSampleTime(value)
    value = validateSamplingGrid(value)
    value = validateTextScalar(name, value)
    value = validateTimeUnit(value)
    value = validateVariable(sys, value)
    variable = variableForSampleTime(variable, Ts)
  end
end
%=============================================================================
