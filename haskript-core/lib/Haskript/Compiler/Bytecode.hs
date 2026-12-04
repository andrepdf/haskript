{-# LANGUAGE CPP #-}

#include <rts/Bytecodes.h>

module Haskript.Compiler.Bytecode
    ( Instr(..)
    , assemble
    , stackFinalWords
    , wordCount
    ) where

import Data.Word

data Instr
    = PushU    !Word16 !Word16
    | PushL    !Word16
    | PushG    !Word16
    | Pack     !Word16 !Word16
    | Unpack   !Word16
    | ApplyP
    | AllocAP  !Word16
    | MakeAP   !Word16 !Word16
    | AllocPAP !Word16 !Word16
    | MakePAP  !Word16 !Word16
    | PushAlts !Word16
    | TestLT   !Word16 !Word16
    | Slide    !Word16 !Word16
    | Enter
    deriving (Eq, Show)

encode :: Instr -> [Word16]
encode = \case
    PushU litIdx count   -> [bci_PUSH_UBX, litIdx, count]
    PushL offset         -> [bci_PUSH_L, offset]
    PushG ptrIdx         -> [bci_PUSH_G, ptrIdx]
    Pack conIdx count    -> [bci_PACK, conIdx, count]
    Unpack count         -> [bci_UNPACK, count]
    ApplyP               -> [bci_PUSH_APPLY_P]
    AllocAP count        -> [bci_ALLOC_AP, count]
    MakeAP offset count  -> [bci_MKAP, offset, count]
    AllocPAP arity count -> [bci_ALLOC_PAP, arity, count]
    MakePAP offset count -> [bci_MKPAP, offset, count]
    PushAlts ptrIdx      -> [bci_PUSH_ALTS_P, ptrIdx]
    TestLT tag jump      -> [bci_TESTLT_P, tag, jump]
    Slide keep delete    -> [bci_SLIDE, keep, delete]
    Enter                -> [bci_ENTER]

assemble :: [Instr] -> [Word16]
assemble = concatMap encode

instrStackEffect :: Instr -> Int
instrStackEffect = \case
    PushU _ count   -> fromIntegral count
    PushL _         -> 1
    PushG _         -> 1
    Pack _ count    -> 1 - fromIntegral count
    Unpack count    -> fromIntegral count
    ApplyP          -> 1
    AllocAP _       -> 1
    MakeAP _ count  -> - (1 + fromIntegral count)
    AllocPAP _ _    -> 1
    MakePAP _ count -> - (1 + fromIntegral count)
    PushAlts _      -> 2
    TestLT _ _      -> 0
    Slide _ delete  -> - (fromIntegral delete)
    Enter           -> -1

stackFinalWords :: [Instr] -> Int
stackFinalWords = sum . fmap instrStackEffect

instrWordCount :: Instr -> Word16
instrWordCount = \case
    PushU _ _    -> 3
    PushL _      -> 2
    PushG _      -> 2
    Pack _ _     -> 3
    Unpack _     -> 2
    ApplyP       -> 1
    AllocAP _    -> 2
    MakeAP _ _   -> 3
    AllocPAP _ _ -> 3
    MakePAP _ _  -> 3
    PushAlts _   -> 2
    TestLT _ _   -> 3
    Slide _ _    -> 3
    Enter        -> 1

wordCount :: [Instr] -> Word16
wordCount = sum . map instrWordCount
