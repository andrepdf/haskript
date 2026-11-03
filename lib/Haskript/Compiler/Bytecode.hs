{-# LANGUAGE CPP #-}

#include <rts/Bytecodes.h>

module Haskript.Compiler.Bytecode
    ( Instr(..)
    , assemble
    ) where

import Data.Word

data Instr
    = PushU    !Word16 !Word16
    | PushL    !Word16
    | PushG    !Word16
    | Pack     !Word16 !Word16
    | ApplyP
    | AllocAP  !Word16
    | MakeAP   !Word16 !Word16
    | AllocPAP !Word16 !Word16
    | MakePAP  !Word16 !Word16
    | Slide    !Word16 !Word16
    | Enter
    deriving (Eq, Show)

encode :: Instr -> [Word16]
encode = \case
    PushU litIdx count   -> [bci_PUSH_UBX, litIdx, count]
    PushL offset         -> [bci_PUSH_L, offset]
    PushG ptrIdx         -> [bci_PUSH_G, ptrIdx]
    Pack conIdx count    -> [bci_PACK, conIdx, count]
    ApplyP               -> [bci_PUSH_APPLY_P]
    AllocAP count        -> [bci_ALLOC_AP, count]
    MakeAP offset count  -> [bci_MKAP, offset, count]
    AllocPAP arity count -> [bci_ALLOC_PAP, arity, count]
    MakePAP offset count -> [bci_MKPAP, offset, count]
    Slide keep delete    -> [bci_SLIDE, keep, delete]
    Enter                -> [bci_ENTER]

assemble :: [Instr] -> [Word16]
assemble = concatMap encode
