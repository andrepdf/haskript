module Haskript.Compiler.Monad
    ( Symbol(..)
    , isLocalS
    , Local(..)
    , emptyLocal
    , Global(..)
    , emptyGlobal
    , CompM
    , runCompM
    , addScope
    , withLocalS
    , withNewLocalS
    , withGlobalS
    , lookupSymbol
    , insertLit
    , insertPtr
    , insertBCO
    , reserveBCO
    ) where

import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import Data.Map.Strict (Map)
import Data.Sequence (Seq, (|>))
import Data.Word
import GHC.Data.SizedSeq
import GHCi.ResolvedBCO

import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq

data Symbol
    = LocalS  !Word16
    | GlobalS !Word16
    deriving (Eq, Show)

isLocalS :: Symbol -> Bool
isLocalS = \case
    LocalS _ -> True
    _        -> False

addLocalS :: Word16 -> Symbol -> Symbol
addLocalS num = \case
    LocalS offset -> LocalS (offset + num)
    symbol        -> symbol

data Local = Local
    { localSymbolTable :: !(Map String Symbol)
    } deriving (Eq, Show)

emptyLocal :: Local
emptyLocal = Local mempty

data Global = Global
    { globalLits :: !(Seq Word)
    , globalPtrs :: !(SizedSeq ResolvedBCOPtr)
    , globalBCOs :: !(Seq ResolvedBCO)
    } deriving (Show)

emptyGlobal :: Global
emptyGlobal = Global mempty emptySS mempty

newtype CompM a = CompM
    { unCompM :: ReaderT Local (StateT Global (Except String)) a
    } deriving
        ( Applicative
        , Functor
        , Monad
        , MonadError String
        , MonadReader Local
        , MonadState Global
        )

runCompM :: Local -> Global -> CompM a -> Either String (a, Global)
runCompM local' global =
    runExcept . flip runStateT global . flip runReaderT local' . unCompM

addScope :: Word16 -> CompM a -> CompM a
addScope num = local $ \local' ->
    let symbolTable = localSymbolTable local'
     in local' { localSymbolTable = Map.map (addLocalS num) symbolTable }

withLocalS :: String -> Word16 -> CompM a -> CompM a
withLocalS key off = local $ \local' ->
    let symbolTable = localSymbolTable local'
     in local' { localSymbolTable = Map.insert key (LocalS off) symbolTable }

withNewLocalS :: String -> CompM a -> CompM a
withNewLocalS key = local $ \local' ->
    let symbolTable = localSymbolTable local'
     in local'
        { localSymbolTable =
            Map.insert key (LocalS 0) $ Map.map (addLocalS 1) symbolTable
        }

withGlobalS :: String -> Word16 -> CompM a -> CompM a
withGlobalS key idx = local $ \local' ->
    let symbolTable = localSymbolTable local'
     in local' { localSymbolTable = Map.insert key (GlobalS idx) symbolTable }

lookupSymbol :: String -> CompM Symbol
lookupSymbol key = do
    symbolTable <- asks localSymbolTable
    case Map.lookup key symbolTable of
        Nothing     -> throwError ("undefined symbol \"" ++ key ++ "\"")
        Just symbol -> pure symbol

insertLit :: Word -> CompM Word16
insertLit lit = do
    lits <- gets globalLits
    -- lookup here to avoid duplicate literals
    case Seq.elemIndexL lit lits of
        Nothing -> do
            let idx = length lits
            modify $ \global -> global { globalLits = lits |> lit }
            pure (fromIntegral idx)
        Just idx -> pure (fromIntegral idx)

insertPtr :: ResolvedBCOPtr -> CompM Word16
insertPtr ptr = do
    ptrs <- gets globalPtrs
    let idx = length ptrs
    modify $ \global -> global { globalPtrs = ptrs `addToSS` ptr }
    pure (fromIntegral idx)

insertBCO :: ResolvedBCO -> CompM ()
insertBCO bco = modify $ \global ->
    global { globalBCOs = (globalBCOs global) |> bco }

reserveBCO :: CompM ResolvedBCOPtr
reserveBCO = do
    bcos <- gets globalBCOs
    pure $ ResolvedBCORef $ fromIntegral (length bcos) + 1
