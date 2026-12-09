'From Cuis7.9 [latest update: #8428] on 9 December 2026 at 3:09:37 pm'!

!Interval reorganize!
('accessing' anyOne at: at:put: extent first increment isEmpty last max min size)
('comparing' = hash)
('adding' add:)
('removing' remove:)
('enumerating' do: permutationsDo: reverseDo:)
('printing' printOn: storeOn:)
('private' setFrom:to:count: species)
('testing' includes: includesAllOf: intersectsRange: isInterval rangeIncludes: strictlyIncludesRange:)
('arithmetic' + -)
('converting' asSourceCodeInterval)
!


!InstructionPrinter reorganize!
('accessing' indent method method: printPC printPC:)
('instruction decoding' blockReturnConstant: blockReturnTop callPrimitive: directedSuperSend:numArgs: doDup doNop doPop jump: jump:if: methodReturnConstant: methodReturnReceiver methodReturnTop popIntoLiteralVariable: popIntoReceiverVariable: popIntoRemoteTemp:inVectorAt: popIntoTemporaryVariable: pushActiveContext pushClosureCopyNumCopiedValues:numArgs:blockSize: pushConsArrayWithElements: pushConstant: pushLiteralVariable: pushNewArrayOfSize: pushReceiver pushReceiverVariable: pushRemoteTemp:inVectorAt: pushTemporaryVariable: send:super:numArgs: storeIntoLiteralVariable: storeIntoReceiverVariable: storeIntoRemoteTemp:inVectorAt: storeIntoTemporaryVariable: trapIfNotInstanceOf:)
('printing' print: stringForReceiverVariableOffset: stringForSelector:numArgs:)
('initialization' indent: printInstructionsOn: printInstructionsOn:do:)
('BytecodeSets-SistaV1-decoding' branchIfInstanceOf:distance: branchIfNotInstanceOf:distance:)
('BytecodeSets-instruction decoding' callInlinePrimitive:)
!


!ChangeSelector reorganize!
('applying' apply)
('remove old implementors - private' removeOldImplementor: removeOldImplementors)
('create new implementors - private' addToSendersIfOldSelectorIsSentIn: compileNewImplementorOf: createNewImplementorOf: createNewImplementors implementorNewSourceCodeOf:)
('rename senders - private' add:to: addMessageSendSelectorKeywordRangesOf:to: addParenthesesRangesOf:to: addRangesForLiteralInLiteralArrayOf:to: addRangesForLiteralOf:to: changesTheSendPrecedence parenthesesRangesOf:in: rangesToKeywordsOf: renameSenders renameSendersIn: sendRangesToReparenthesizeIn: withoutTheRangesToNewStringsInsideAnotherOf:)
('implementors/senders' implementorsSize sendersSize)
('initialization' initializeFrom:to:implementors:senders:)
('selectors' newSelector)
('changes' changes)
!

