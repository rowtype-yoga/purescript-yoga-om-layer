-- @inline export runLayer arity=2
module Yoga.Om.Layer
  ( OmLayer
  , ParOmLayer
  , Scope
  , makeLayer
  , makeScopedLayer
  , bracketLayer
  , acquireRelease
  , fresh
  , runLayer
  , runScoped
  , runScopedWith
  , withScoped
  , withScopedWith
  , scoped
  , combineRequirements
  , withValue
  , provide
  , (>->)
  , recovering
  , repeating
  , wireLayers
  , wireLayersDebug
  , class FilterScope
  , class FindProvider
  , class FindProviderMatch
  , class HasLabel
  , class EmitEdges
  , class DashesFor
  , class BoxTop, class BoxMid, class BoxBot
  , class RenderDepChildNode
  , class IsNotProvided
  , class HasDirectMissing, class HasDirectMissingOr
  , class FindLayerReqs
  , class RenderProviderDeps
  , class RenderDepTree
  , class FirstProvLabel
  , class PrintLayerDispatch
  , class PrintLayersRL
  , class PrintEdgesRL
  , class PrintLayersASCII
  , class PrintEdgesASCII
  , NotProvided
  , class CheckAllProvided
  , class CheckAllLabelsExist
  , class CheckLabelExists
  , class TopoWire, topoWire
  , class AllLabelsIn
  , class FindReady
  , class FindReadyDispatch
  ) where

import Prelude

import Control.Alt (class Alt)
import Control.Alt as Alt
import Control.Alternative (class Alternative)
import Control.Monad.Error.Class (class MonadError, class MonadThrow, catchError, throwError)
import Control.Monad.Reader (class MonadAsk, class MonadReader)
import Control.Monad.Reader as Reader
import Control.Monad.Rec.Class (class MonadRec, Step(..), tailRecM)
import Control.Parallel (class Parallel)
import Control.Parallel as Parallel
import Control.Plus (class Plus)
import Control.Plus as Plus
import Data.Symbol (class IsSymbol)
import Data.Variant (Variant)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.Variant (class VariantMatchCases, onMatch)
import Effect (Effect)
import Effect.Aff (Aff, bracket)
import Effect.Aff.Retry (RetryPolicyM, RetryStatus, applyAndDelay, defaultRetryStatus)
import Effect.Aff.Class (class MonadAff)
import Effect.Aff.Class as Aff
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class (class MonadEffect, liftEffect) as Effect
import Effect.Exception (Error)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (Foreign)
import Prim.Row (class Nub, class Union)
import Prim.Row as Row
import Type.Proxy (Proxy(..))
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Prim.Boolean (True, False)
import Prim.Symbol (class Append, class Cons)
import Type.Data.Boolean (class And)
import Type.RowList (class RowListAppend)
import Prim.TypeError (class Fail, class Warn, Above, Beside, Doc, Quote, Text)
import Record as Record
import Record.Studio (class Keys)
import Type.Equality (class TypeEquals)
import Unsafe.Coerce (unsafeCoerce)
import Yoga.Om (Om, ParOm)
import Yoga.Om as Om
import Yoga.Om.Error (Exception)

-- =============================================================================
-- Scope — a first-class representation of resource lifetime
-- =============================================================================

-- | A first-class representation of resource lifetime and memoization.
-- | Finalizers are registered via `acquireRelease` and run in reverse order
-- | when the scope is closed. Layers are automatically memoized by identity
-- | within a scope — the same layer value builds only once.
newtype Scope = Scope
  { finalizers :: Ref (Array (Aff Unit))
  , cache :: Ref (Map Int Dynamic)
  }

-- | Opaque box for cached values, retrieved via `unsafeCoerce`. `Foreign` rather than
-- | a foreign data type, so the Go backend can box and unbox any value with it.
type Dynamic = Foreign

toDynamic :: forall a. a -> Dynamic
toDynamic = unsafeCoerce

fromDynamic :: forall a. Dynamic -> a
fromDynamic = unsafeCoerce

-- | Create a fresh, empty scope.
newScope :: Effect Scope
newScope = do
  finalizers <- Ref.new []
  cache <- Ref.new Map.empty
  pure (Scope { finalizers, cache })

-- | Register a finalizer to run when this scope closes.
addFinalizer :: Scope -> Aff Unit -> Effect Unit
addFinalizer (Scope s) fin = Ref.modify_ (_ <> [ fin ]) s.finalizers

-- | Close the scope, running all registered finalizers in reverse order.
closeScope :: Scope -> Aff Unit
closeScope (Scope s) = do
  fins <- liftEffect $ Ref.read s.finalizers
  for_ (Array.reverse fins) identity

-- =============================================================================
-- Unique layer IDs
-- =============================================================================

foreign import nextId :: Effect Int
foreign import tryGetScope :: forall r. Record r -> Nullable Scope

-- | Generate a unique layer ID. Uses unsafePerformEffect since layer
-- | construction is at module init time (like Scala's `object` identity).
-- | This is a function (Unit -> Int) to ensure each call site gets a unique ID.
freshId :: Unit -> Int
freshId _ = unsafePerformEffect nextId

-- =============================================================================
-- OmLayer
-- =============================================================================

-- | A layer that requires dependencies (req), may fail with (err),
-- | and produces a value (typically Record prov).
-- | Each layer has a unique identity used for automatic memoization within a Scope.
data OmLayer req err a = OmLayer Int (Om (Record req) err a)

-- =============================================================================
-- ParOmLayer — parallel counterpart
-- =============================================================================

data ParOmLayer req err a = ParOmLayer (ParOm (Record req) err a)

-- =============================================================================
-- Instances
-- =============================================================================

instance Functor (OmLayer req err) where
  map f layer = OmLayer (freshId unit) (map f (buildLayer layer))

instance Apply (OmLayer req err) where
  apply f a = OmLayer (freshId unit) (apply (buildLayer f) (buildLayer a))

instance Applicative (OmLayer req err) where
  pure a = OmLayer (freshId unit) (pure a)

instance Bind (OmLayer req err) where
  bind layer f = OmLayer (freshId unit) do
    a <- buildLayer layer
    buildLayer (f a)

instance Monad (OmLayer req err)

instance MonadEffect (OmLayer req err) where
  liftEffect eff = OmLayer (freshId unit) (Effect.liftEffect eff)

instance MonadAff (OmLayer req err) where
  liftAff aff = OmLayer (freshId unit) (Aff.liftAff aff)

instance MonadAsk (Record req) (OmLayer req err) where
  ask = OmLayer (freshId unit) Reader.ask

instance MonadReader (Record req) (OmLayer req err) where
  local f layer = OmLayer (freshId unit) (Reader.local f (buildLayer layer))

instance MonadThrow (Variant (Exception err)) (OmLayer req err) where
  throwError e = OmLayer (freshId unit) (throwError e)

instance MonadError (Variant (Exception err)) (OmLayer req err) where
  catchError layer handler = OmLayer (freshId unit) (catchError (buildLayer layer) (\e -> buildLayer (handler e)))

instance MonadRec (OmLayer req err) where
  tailRecM f a = OmLayer (freshId unit) (tailRecM (\x -> buildLayer (f x)) a)

instance Semigroup a => Semigroup (OmLayer req err a) where
  append a b = OmLayer (freshId unit) (append (buildLayer a) (buildLayer b))

instance Alt (OmLayer req err) where
  alt a b = OmLayer (freshId unit) (Alt.alt (buildLayer a) (buildLayer b))

instance Plus (OmLayer req err) where
  empty = OmLayer (freshId unit) Plus.empty

instance Functor (ParOmLayer req err) where
  map f (ParOmLayer p) = ParOmLayer (map f p)

instance Apply (ParOmLayer req err) where
  apply (ParOmLayer f) (ParOmLayer a) = ParOmLayer (apply f a)

instance Applicative (ParOmLayer req err) where
  pure a = ParOmLayer (pure a)

instance Alt (ParOmLayer req err) where
  alt (ParOmLayer a) (ParOmLayer b) = ParOmLayer (Alt.alt a b)

instance Plus (ParOmLayer req err) where
  empty = ParOmLayer Plus.empty

instance Alternative (ParOmLayer req err)

instance Parallel (ParOmLayer req err) (OmLayer req err) where
  parallel (OmLayer _ om) = ParOmLayer (Parallel.parallel om)
  sequential (ParOmLayer p) = OmLayer (freshId unit) (Parallel.sequential p)

-- =============================================================================
-- Automatic memoization
-- =============================================================================

-- | Wrap an Om computation with cache logic.
-- | If a scope is available in the context, checks/populates the cache by layer ID.
-- | If no scope is present, runs the computation directly.
withCache :: forall req err a. Int -> Om (Record req) err a -> Om (Record req) err a
withCache layerId om = do
  ctx <- Om.ask
  case toMaybe (tryGetScope ctx) of
    Nothing -> om
    Just (Scope s) -> do
      cached <- liftEffect $ Map.lookup layerId <$> Ref.read s.cache
      case cached of
        Just hit -> pure (fromDynamic hit)
        Nothing -> do
          prov <- om
          liftEffect $ Ref.modify_ (Map.insert layerId (toDynamic prov)) s.cache
          pure prov

-- =============================================================================
-- Layer constructors
-- =============================================================================

-- | Create a layer from an Om computation.
-- | The layer is automatically memoized within a Scope — the same layer value
-- | used in multiple branches of a dependency graph builds only once.
makeLayer :: forall req err a. Om (Record req) err a -> OmLayer req err a
makeLayer om = OmLayer (freshId unit) om

-- | Extract the Om from a layer, wrapped with cache logic.
buildLayer :: forall req err a. OmLayer req err a -> Om (Record req) err a
buildLayer (OmLayer layerId om) = withCache layerId om

-- | Create a scoped layer with acquire/release semantics.
-- | The release function runs when the enclosing scope closes.
-- | The layer requires `scope :: Scope` in its context.
makeScopedLayer
  :: forall req prov err
   . Om { scope :: Scope | req } err (Record prov)
  -> (Record prov -> Aff Unit)
  -> OmLayer (scope :: Scope | req) err (Record prov)
makeScopedLayer acquire release = makeLayer do
  acquireRelease acquire release

-- | Bracket-style scoped layer: acquire a resource, register its release,
-- | then build provisions from it.
bracketLayer
  :: forall req prov resource err
   . Om { scope :: Scope | req } err resource
  -> (resource -> Aff Unit)
  -> (resource -> Om { scope :: Scope | req } err (Record prov))
  -> OmLayer (scope :: Scope | req) err (Record prov)
bracketLayer acquire release use = makeLayer do
  resource <- acquireRelease acquire (\r -> release r)
  use resource

-- | Acquire a resource and register its release with the current scope.
-- | This is the core scoped resource primitive — the PureScript equivalent
-- | of ZIO's `ZIO.acquireRelease`.
acquireRelease
  :: forall ctx err a
   . Om { scope :: Scope | ctx } err a
  -> (a -> Aff Unit)
  -> Om { scope :: Scope | ctx } err a
acquireRelease acquire release = do
  a <- acquire
  { scope } <- Om.ask
  addFinalizer scope (release a) # liftEffect
  pure a

-- | Create a fresh (non-memoized) copy of a layer.
-- | The new layer has a unique identity and will always build independently,
-- | even within the same scope.
fresh :: forall req err a. OmLayer req err a -> OmLayer req err a
fresh (OmLayer _ om) = OmLayer (freshId unit) om

-- =============================================================================
-- Custom Type Errors for Missing Dependencies
-- =============================================================================

-- | Check if all required dependencies are provided.
-- If not, show a helpful diff of required vs available.
class CheckAllProvided (required :: Row Type) (available :: Row Type)

instance
  ( RowToList required reqList
  , RowToList available availList
  , CheckAllLabelsExist reqList availList required available
  ) =>
  CheckAllProvided required available

-- | Check that all labels in required RowList exist in available RowList.
-- Pass along the original rows for better error messages.
class CheckAllLabelsExist (required :: RowList Type) (available :: RowList Type) (requiredRow :: Row Type) (availableRow :: Row Type)

instance CheckAllLabelsExist Nil available requiredRow availableRow

instance
  ( CheckLabelExists label ty available requiredRow availableRow
  , CheckAllLabelsExist tail available requiredRow availableRow
  ) =>
  CheckAllLabelsExist (Cons label ty tail) available requiredRow availableRow

-- | Check if a single label exists in the available RowList.
class CheckLabelExists (label :: Symbol) (ty :: Type) (available :: RowList Type) (requiredRow :: Row Type) (availableRow :: Row Type)

instance
  TypeEquals ty ty' =>
  CheckLabelExists label ty (Cons label ty' tail) requiredRow availableRow

else instance
  CheckLabelExists label ty tail requiredRow availableRow =>
  CheckLabelExists label ty (Cons otherLabel otherTy tail) requiredRow availableRow

else instance
  Fail
    ( Above
        (Text "Missing required dependency!")
        ( Above
            (Text "")
            ( Above
                (Text "The first missing field is: ")
                ( Above
                    (Quote label)
                    ( Above
                        (Text "")
                        ( Above
                            (Text "The layer requires: ")
                            ( Above
                                (Quote requiredRow)
                                ( Above
                                    (Text "")
                                    ( Above
                                        (Text "But you provided: ")
                                        (Quote availableRow)
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    ) =>
  CheckLabelExists label ty Nil requiredRow availableRow

-- =============================================================================
-- Running layers
-- =============================================================================

-- | Run a layer with a given context, with custom error if requirements aren't met.
-- | `runLayer` requires a closed requirement row. If you have an open layer like
-- | `OmLayer (db :: Db | r) err a`, specialize it to a closed row before running
-- | it directly.
runLayer
  :: forall req err a available
   . CheckAllProvided req available
  => Keys req
  => Record available
  -> OmLayer req err a
  -> Om (Record available) err a
runLayer _ctx layer = widenCtx (buildLayer layer)
  where
  widenCtx :: Om (Record req) err a -> Om (Record available) err a
  widenCtx = unsafeCoerce

-- | Build a fully-provided scoped layer, return the provisions.
-- | All finalizers run after the provisions are returned.
-- | For layers with typed errors, use `runScopedWith`.
runScoped
  :: forall prov
   . OmLayer (scope :: Scope) () (Record prov)
  -> Aff (Record prov)
runScoped layer = withScoped layer pure

-- | Build a fully-provided scoped layer and pass the provisions to a callback.
-- | A fresh `Scope` is created and closed when the callback completes,
-- | running all finalizers in reverse order — whether by success, failure,
-- | or interruption.
-- | For layers with typed errors, use `withScopedWith`.
withScoped
  :: forall prov a
   . OmLayer (scope :: Scope) () (Record prov)
  -> (Record prov -> Aff a)
  -> Aff a
withScoped = withScopedWith { exception: throwError }

-- | Like `runScoped` but accepts error handlers for layers with typed errors.
runScopedWith
  :: forall prov r rl err_ err
   . RowToList (exception :: Error -> Aff (Record prov) | r) rl
  => VariantMatchCases rl err_ (Aff (Record prov))
  => Union err_ () (exception :: Error | err)
  => { exception :: Error -> Aff (Record prov) | r }
  -> OmLayer (scope :: Scope) err (Record prov)
  -> Aff (Record prov)
runScopedWith handlers layer = withScopedWith handlers layer pure

-- | Like `withScoped` but accepts error handlers for layers with typed errors.
withScopedWith
  :: forall prov a r rl err_ err
   . RowToList (exception :: Error -> Aff (Record prov) | r) rl
  => VariantMatchCases rl err_ (Aff (Record prov))
  => Union err_ () (exception :: Error | err)
  => { exception :: Error -> Aff (Record prov) | r }
  -> OmLayer (scope :: Scope) err (Record prov)
  -> (Record prov -> Aff a)
  -> Aff a
withScopedWith handlers layer callback = bracket acquire release use
  where
  acquire = do
    scope <- newScope # liftEffect
    let om = buildLayer layer
    prov <- Om.runOm { scope } handlers om
    pure { scope, prov }
  release { scope } = closeScope scope
  use { prov } = callback prov

scoped
  :: forall prov a r rl err_ err
   . RowToList (exception :: Error -> Aff (Record prov) | r) rl
  => VariantMatchCases rl err_ (Aff (Record prov))
  => Union err_ () (exception :: Error | err)
  => { exception :: Error -> Aff (Record prov) | r }
  -> OmLayer (scope :: Scope) err (Record prov)
  -> (Record prov -> Aff a)
  -> Aff a
scoped = withScopedWith

-- =============================================================================
-- Horizontal composition — combine two layers with automatic deduplication
-- =============================================================================

combineRequirements
  :: forall req1 req2 prov1 prov2 err1 err2 provMerged reqMerged reqDeduped errMerged errDeduped _req1 _req2 _err1 _err2
   . Union req1 req2 reqMerged
  => Nub reqMerged reqDeduped
  => Union req1 _req1 reqDeduped
  => Union req2 _req2 reqDeduped
  => Union err1 err2 errMerged
  => Nub errMerged errDeduped
  => Union err1 _err1 errDeduped
  => Union err2 _err2 errDeduped
  => Union prov1 prov2 provMerged
  => Nub provMerged provMerged
  => Keys req1
  => Keys req2
  => OmLayer req1 err1 (Record prov1)
  -> OmLayer req2 err2 (Record prov2)
  -> OmLayer reqDeduped errDeduped (Record provMerged)
combineRequirements layer1 layer2 = OmLayer (freshId unit) do
  rec1 <- Om.expand (buildLayer layer1)
  rec2 <- Om.expand (buildLayer layer2)
  pure (Record.merge rec1 rec2)

withValue
  :: forall req err prov1 prov2 provMerged
   . Union prov1 prov2 provMerged
  => Nub provMerged provMerged
  => Record prov1
  -> OmLayer req err (Record prov2)
  -> OmLayer req err (Record provMerged)
withValue defaults layer = OmLayer (freshId unit) do
  rec <- buildLayer layer
  pure (Record.merge defaults rec)

-- =============================================================================
-- Vertical composition — feed output of one layer into input of another
-- =============================================================================

provide
  :: forall req prov1 prov2 err1 err2 req2 reqOut errMerged errDeduped _req _prov1 _err1 _err2
   . Union req _req req
  => Union prov1 _prov1 prov1
  => Union err1 err2 errMerged
  => Nub errMerged errDeduped
  => Union err1 _err1 errDeduped
  => Union err2 _err2 errDeduped
  => Union prov1 req reqOut
  => Nub reqOut reqOut
  => Union req2 _prov1 reqOut
  => Keys req
  => Keys prov1
  => Keys req2
  => OmLayer req2 err2 (Record prov2)
  -> OmLayer req err1 (Record prov1)
  -> OmLayer req errDeduped (Record prov2)
provide l2 l1 = OmLayer (freshId unit) do
  prov1 <- Om.expand (buildLayer l1)
  Om.expand (buildLayer l2) # Om.widenCtx prov1

infixl 9 provide as >->

-- =============================================================================
-- Retry / Repeat on layers
-- =============================================================================

recovering
  :: forall req err rest a
       (handlersRL :: RowList Type)
       (handlers :: Row Type)
       (handled :: Row Type)
   . RowToList handlers handlersRL
  => VariantMatchCases handlersRL handled (Om (Record req) err Boolean)
  => Union handled rest (exception :: Error | err)
  => RetryPolicyM (Om (Record req) err)
  -> (RetryStatus -> Record handlers)
  -> OmLayer req err a
  -> OmLayer req err a
recovering policy mkChecks (OmLayer layerId om) =
  OmLayer layerId (go defaultRetryStatus)
  where
  go status =
    catchError om (handleErr status)

  handleErr status variant = do
    let shouldRetry = variant # onMatch (mkChecks status) (\_ -> pure false)
    ifM shouldRetry
      (applyAndDelay policy status >>= maybe (throwError variant) go)
      (throwError variant)

repeating
  :: forall req err a
   . RetryPolicyM (Om (Record req) err)
  -> (RetryStatus -> a -> Om (Record req) err Boolean)
  -> OmLayer req err a
  -> OmLayer req err a
repeating policy shouldRepeat (OmLayer layerId om) =
  OmLayer layerId (go defaultRetryStatus)
  where
  go status = do
    result <- om
    ifM (shouldRepeat status result)
      (applyAndDelay policy status >>= maybe (pure result) go)
      (pure result)


-- =============================================================================
-- Topological auto-wiring (order-independent)
-- =============================================================================

-- | Check if ALL labels in `needles` exist in `haystack`, returning a Boolean.
class AllLabelsIn (needles :: RowList Type) (haystack :: RowList Type) (result :: Boolean)
  | needles haystack -> result

instance AllLabelsIn Nil haystack True

instance
  ( HasLabel label haystack found
  , AllLabelsIn tail haystack tailResult
  , And found tailResult result
  ) =>
  AllLabelsIn (Cons label ty tail) haystack result

-- | Dispatch based on whether a layer is ready (deps satisfied).
class FindReadyDispatch
    (ready :: Boolean)
    (sym :: Symbol)
    (layer :: Type)
    (tail :: RowList Type)
    (available :: RowList Type)
    (allLayersRL :: RowList Type)
    (foundSym :: Symbol)
    (foundLayer :: Type)
    (rest :: RowList Type)
  | ready sym layer tail available allLayersRL -> foundSym foundLayer rest

instance FindReadyDispatch True sym layer tail available allLayersRL sym layer tail

else instance
  FindReady tail available allLayersRL foundSym foundLayer rest' =>
  FindReadyDispatch False sym layer tail available allLayersRL foundSym foundLayer (Cons sym layer rest')

-- | Scan candidates for the first layer whose requirements are satisfied.
class FindReady
    (candidates :: RowList Type)
    (available :: RowList Type)
    (allLayersRL :: RowList Type)
    (sym :: Symbol)
    (layer :: Type)
    (rest :: RowList Type)
  | candidates available allLayersRL -> sym layer rest

instance
  ( PrintLayersASCII allLayersRL graphDoc
  , Fail
      ( Above (Text "")
          ( Above (Text "Dependency not provided!")
              ( Above (Text "")
                  ( Above (Text "No remaining layer has all its dependencies satisfied.")
                      ( Above (Text "")
                          ( Above (Text "Dependency graph:") graphDoc
                          )
                      )
                  )
              )
          )
      )
  ) =>
  FindReady Nil available allLayersRL sym layer rest

else instance
  ( RowToList req reqRL
  , AllLabelsIn reqRL available isReady
  , FindReadyDispatch isReady sym (OmLayer req err (Record prov)) tail available allLayersRL foundSym foundLayer rest
  ) =>
  FindReady (Cons sym (OmLayer req err (Record prov)) tail) available allLayersRL foundSym foundLayer rest

-- | Topologically sort and wire layers. Each iteration finds a layer whose
-- | dependencies are already satisfied, processes it, and adds its provisions.
class TopoWire
    (remaining :: RowList Type)
    (layers :: Row Type)
    (accReq :: Row Type)
    (accErr :: Row Type)
    (accProv :: Row Type)
    (resReq :: Row Type)
    (resErr :: Row Type)
    (resProv :: Row Type)
  | remaining layers accReq accErr accProv -> resReq resErr resProv
  where
  topoWire
    :: Proxy remaining
    -> Record layers
    -> OmLayer accReq accErr (Record accProv)
    -> OmLayer resReq resErr (Record resProv)

instance TopoWire Nil layers accReq accErr accProv accReq accErr accProv where
  topoWire _ _ acc = acc

else instance
  ( RowToList layers allLayersRL
  , RowToList accProv accProvRL
  , RowToList accReq accReqRL
  , RowListAppend accProvRL accReqRL availableRL
  , FindReady remaining availableRL allLayersRL readySym (OmLayer nextReq nextErr (Record nextProv)) rest
  , IsSymbol readySym
  , Row.Cons readySym (OmLayer nextReq nextErr (Record nextProv)) _rest layers
  -- next's requirements must be subset of (accProv + accReq)
  , Union accProv accReq provReqOut
  , Nub provReqOut provReqOut
  , Union nextReq _nextReqRest provReqOut
  , Keys nextReq
  , Keys accReq
  , Keys accProv
  -- merge errors
  , Union accErr nextErr errMergedRaw
  , Nub errMergedRaw errMerged
  , Union accErr _e1 errMerged
  , Union nextErr _e2 errMerged
  -- merge provisions
  , Union accProv nextProv provMerged
  , Nub provMerged provMerged
  -- recurse
  , TopoWire rest layers accReq errMerged provMerged resReq resErr resProv
  ) =>
  TopoWire remaining layers accReq accErr accProv resReq resErr resProv where
  topoWire _ layers acc =
    topoWire (Proxy :: Proxy rest) layers combined
    where
    next :: OmLayer nextReq nextErr (Record nextProv)
    next = Record.get (Proxy :: Proxy readySym) layers

    combined :: OmLayer accReq errMerged (Record provMerged)
    combined = OmLayer (freshId unit) do
      accProv <- Om.expandErr (buildLayer acc)
      nextProv <- Om.expand (buildLayer next) # Om.widenCtx accProv
      pure (Record.merge accProv nextProv)

wireLayers
  :: forall layers rl req err prov
   . RowToList layers rl
  => TopoWire rl layers (scope :: Scope) () () req err prov
  => Record layers
  -> OmLayer req err (Record prov)
wireLayers layers =
  topoWire (Proxy :: Proxy rl) layers seed
  where
  seed = pure {} :: OmLayer (scope :: Scope) () (Record ())

-- =============================================================================
-- Debug graph printing (D2 diagram)
-- =============================================================================

-- | Remove `scope :: Scope` from a RowList (it's always present, just noise).
class FilterScope (rl :: RowList Type) (out :: RowList Type) | rl -> out

instance FilterScope Nil Nil
instance FilterScope (Cons "scope" Scope tail) tail
else instance FilterScope tail out => FilterScope (Cons sym ty tail) (Cons sym ty out)

-- | Marker symbol for unresolved dependencies.
type NotProvided :: Symbol
type NotProvided = "???"

-- | Given a label, find which layer in the RowList provides it.
class FindProvider (label :: Symbol) (rl :: RowList Type) (provider :: Symbol) | label rl -> provider

instance FindProvider label Nil NotProvided

else instance
  ( RowToList prov provRL
  , HasLabel label provRL hasIt
  , FindProviderMatch hasIt label sym (Cons sym (OmLayer req err (Record prov)) tail) provider
  ) =>
  FindProvider label (Cons sym (OmLayer req err (Record prov)) tail) provider

-- | Dispatch based on whether the current layer has the label.
class FindProviderMatch (hasIt :: Boolean) (label :: Symbol) (sym :: Symbol) (rl :: RowList Type) (provider :: Symbol) | hasIt label sym rl -> provider

instance FindProviderMatch True label sym rl sym

else instance
  FindProvider label tail provider =>
  FindProviderMatch False label sym (Cons sym ty tail) provider

-- | Check if a RowList contains a given label.
class HasLabel (label :: Symbol) (rl :: RowList Type) (result :: Boolean) | label rl -> result

instance HasLabel label Nil False
instance HasLabel label (Cons label ty tail) True
else instance HasLabel label tail result => HasLabel label (Cons sym ty tail) result

-- | Emit D2 edges for one consumer: "provider -> consumer" per requirement.
class EmitEdges (consumer :: Symbol) (reqRL :: RowList Type) (allLayers :: RowList Type) (doc :: Doc) | consumer reqRL allLayers -> doc

instance EmitEdges consumer Nil allLayers (Text "")

else instance
  ( FindProvider label allLayers provider
  , Append "  " provider s0
  , Append s0 " --> " s1
  , Append s1 consumer line
  , EmitEdges consumer tail allLayers restDoc
  ) =>
  EmitEdges consumer (Cons label ty tail) allLayers (Above (Text line) restDoc)

-- | Walk all layers emitting D2 edges (mermaid format for wireLayersDebug).
class PrintLayersRL (rl :: RowList Type) (doc :: Doc) | rl -> doc
class PrintEdgesRL (rl :: RowList Type) (allLayers :: RowList Type) (doc :: Doc) | rl allLayers -> doc

instance PrintLayersRL Nil (Text "")
else instance PrintEdgesRL rl rl doc => PrintLayersRL rl doc

instance PrintEdgesRL Nil allLayers (Text "")

else instance
  ( RowToList req reqRL
  , FilterScope reqRL filteredReqRL
  , EmitEdges sym filteredReqRL allLayers edgeDoc
  , PrintEdgesRL tail allLayers restDoc
  ) =>
  PrintEdgesRL (Cons sym (OmLayer req err (Record prov)) tail) allLayers (Above edgeDoc restDoc)

-- | Map a symbol to same-length dashes (for box borders).
class DashesFor (sym :: Symbol) (dashes :: Symbol) | sym -> dashes

instance DashesFor "" ""

else instance
  ( Cons head tail sym
  , DashesFor tail rest
  , Append "─" rest dashes
  ) =>
  DashesFor sym dashes

-- | Build box parts from a symbol.
class BoxTop (sym :: Symbol) (result :: Symbol) | sym -> result

instance
  ( DashesFor sym dashes
  , Append "╭─" dashes s0
  , Append s0 "─╮" result
  ) =>
  BoxTop sym result

class BoxMid (sym :: Symbol) (result :: Symbol) | sym -> result

instance
  ( Append "│ " sym s0
  , Append s0 " │" result
  ) =>
  BoxMid sym result

class BoxBot (sym :: Symbol) (result :: Symbol) | sym -> result

instance
  ( DashesFor sym dashes
  , Append "╰─" dashes s0
  , Append s0 "─╯" result
  ) =>
  BoxBot sym result

-- | Render a single dependency child node (dispatches on provided vs missing).
class RenderDepChildNode
  (isNotProvided :: Boolean) (provider :: Symbol) (label :: Symbol) (ty :: Type)
  (prePrefix :: Symbol) (contPrefix :: Symbol) (branchPrefix :: Symbol)
  (allLayers :: RowList Type) (doc :: Doc)
  | isNotProvided provider label ty prePrefix contPrefix branchPrefix allLayers -> doc

-- Missing dep: boxed label, type outside
instance
  ( BoxTop label topLine, BoxMid label midLine, BoxBot label botLine
  , Append prePrefix topLine topFull
  , Append branchPrefix midLine midFull
  , Append contPrefix botLine botFull
  ) =>
  RenderDepChildNode True provider label ty prePrefix contPrefix branchPrefix allLayers
    (Above (Text topFull) (Above (Beside (Text midFull) (Beside (Text " :: ") (Beside (Quote ty) (Text "  <-- ⚠️  not provided")))) (Text botFull)))

-- Provided dep: boxed label, then recurse into provider's sub-tree
instance
  ( BoxTop label topLine, BoxMid label midLine, BoxBot label botLine
  , Append prePrefix topLine topFull
  , Append branchPrefix midLine midFull
  , Append contPrefix botLine botFull
  , Append contPrefix " " subTreePrefix
  , RenderProviderDeps provider subTreePrefix allLayers subDoc
  ) =>
  RenderDepChildNode False provider label ty prePrefix contPrefix branchPrefix allLayers
    (Above (Text topFull) (Above (Text midFull) (Above (Text botFull) subDoc)))

-- | Is this provider the NotProvided marker?
class IsNotProvided (provider :: Symbol) (result :: Boolean) | provider -> result
instance IsNotProvided NotProvided True
else instance IsNotProvided other False

-- | Does any requirement in this RowList resolve to NotProvided?
class HasDirectMissing (reqRL :: RowList Type) (allLayers :: RowList Type) (result :: Boolean)
  | reqRL allLayers -> result

instance HasDirectMissing Nil allLayers False

else instance
  ( FindProvider label allLayers provider
  , IsNotProvided provider isMissing
  , HasDirectMissingOr isMissing tail allLayers result
  ) =>
  HasDirectMissing (Cons label ty tail) allLayers result

class HasDirectMissingOr (found :: Boolean) (tail :: RowList Type) (allLayers :: RowList Type) (result :: Boolean)
  | found tail allLayers -> result

instance HasDirectMissingOr True tail allLayers True

else instance
  HasDirectMissing tail allLayers result =>
  HasDirectMissingOr False tail allLayers result

-- | Look up a layer's requirements by name.
class FindLayerReqs (sym :: Symbol) (allLayers :: RowList Type) (reqRL :: RowList Type)
  | sym allLayers -> reqRL

instance
  RowToList req reqRL =>
  FindLayerReqs sym (Cons sym (OmLayer req err (Record prov)) tail) reqRL

else instance
  FindLayerReqs sym tail reqRL =>
  FindLayerReqs sym (Cons other otherLayer tail) reqRL

-- | Render a provider's sub-tree (stops at NotProvided or roots).
class RenderProviderDeps
  (provider :: Symbol) (prefix :: Symbol) (allLayers :: RowList Type) (doc :: Doc)
  | provider prefix allLayers -> doc

instance RenderProviderDeps NotProvided prefix allLayers (Text "")

else instance
  ( FindLayerReqs provider allLayers reqRL
  , FilterScope reqRL filteredReqRL
  , RenderDepTree prefix filteredReqRL allLayers doc
  ) =>
  RenderProviderDeps provider prefix allLayers doc

-- | Render a dependency tree with tree connectors.
class RenderDepTree
  (prefix :: Symbol) (reqRL :: RowList Type) (allLayers :: RowList Type) (doc :: Doc)
  | prefix reqRL allLayers -> doc

instance RenderDepTree prefix Nil allLayers (Text "")

-- Last child: └───
else instance
  ( FindProvider label allLayers provider
  , IsNotProvided provider isNP
  , Append prefix "│   " prePrefix
  , Append prefix "    " contPrefix
  , Append prefix "└───" branchPrefix
  , RenderDepChildNode isNP provider label ty prePrefix contPrefix branchPrefix allLayers doc
  ) =>
  RenderDepTree prefix (Cons label ty Nil) allLayers doc

-- Non-last child: ├───
else instance
  ( FindProvider label allLayers provider
  , IsNotProvided provider isNP
  , Append prefix "│   " contPrefix
  , Append prefix "├───" branchPrefix
  , RenderDepChildNode isNP provider label ty contPrefix contPrefix branchPrefix allLayers childDoc
  , RenderDepTree prefix tail allLayers restDoc
  ) =>
  RenderDepTree prefix (Cons label ty tail) allLayers (Above childDoc restDoc)

-- | Extract the first label from a RowList.
class FirstProvLabel (rl :: RowList Type) (label :: Symbol) | rl -> label
instance FirstProvLabel (Cons label ty tail) label

-- | Dispatch: skip layers without missing deps, render tree for others.
class PrintLayerDispatch
  (show :: Boolean) (displayName :: Symbol) (filteredReqRL :: RowList Type)
  (tail :: RowList Type) (allLayers :: RowList Type) (doc :: Doc)
  | show displayName filteredReqRL tail allLayers -> doc

instance
  PrintEdgesASCII tail allLayers doc =>
  PrintLayerDispatch False displayName filteredReqRL tail allLayers doc

else instance
  ( BoxTop displayName topLine, BoxMid displayName midLine, BoxBot displayName botLine
  , RenderDepTree " " filteredReqRL allLayers treeDoc
  , PrintEdgesASCII tail allLayers restDoc
  ) =>
  PrintLayerDispatch True displayName filteredReqRL tail allLayers
    (Above (Text topLine) (Above (Text midLine) (Above (Text botLine) (Above treeDoc (Above (Text "") restDoc)))))

-- | Walk all layers emitting ASCII dependency trees (for error messages).
class PrintLayersASCII (rl :: RowList Type) (doc :: Doc) | rl -> doc
class PrintEdgesASCII (rl :: RowList Type) (allLayers :: RowList Type) (doc :: Doc) | rl allLayers -> doc

instance PrintLayersASCII Nil (Text "")
else instance PrintEdgesASCII rl rl doc => PrintLayersASCII rl doc

instance PrintEdgesASCII Nil allLayers (Text "")

else instance
  ( RowToList req reqRL
  , FilterScope reqRL filteredReqRL
  , RowToList prov provRL
  , FirstProvLabel provRL displayName
  , HasDirectMissing filteredReqRL allLayers hasMissing
  , PrintLayerDispatch hasMissing displayName filteredReqRL tail allLayers doc
  ) =>
  PrintEdgesASCII (Cons sym (OmLayer req err (Record prov)) tail) allLayers doc

wireLayersDebug
  :: forall layers rl req err prov doc
   . RowToList layers rl
  => PrintLayersRL rl doc
  => Warn (Above (Text "") (Above (Text "%%{init: {\"flowchart\": {\"defaultRenderer\": \"elk\"}} }%%") (Above (Text "flowchart LR") doc)))
  => TopoWire rl layers (scope :: Scope) () () req err prov
  => Record layers
  -> OmLayer req err (Record prov)
wireLayersDebug = wireLayers
