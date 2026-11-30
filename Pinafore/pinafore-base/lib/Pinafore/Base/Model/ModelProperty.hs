module Pinafore.Base.Model.ModelProperty where

import Changes.Core
import Shapes

import Pinafore.Base.Entity
import Pinafore.Base.EntityMap
import Pinafore.Base.Know
import Pinafore.Base.Model.LensAttribute
import Pinafore.Base.Model.LensProperty
import Pinafore.Base.Model.Model
import Pinafore.Base.Model.ModelBased

type ModelAttribute ap aq bp bq = ModelBased (StorageLensAttribute ap aq bp bq)

type ModelProperty ap aq bp bq = ModelBased (StorageLensProperty ap aq bp bq)

modelPropertyAttribute :: ModelProperty ap aq bp bq -> ModelAttribute ap aq bp bq
modelPropertyAttribute = mapModelBased slpAttribute

applyModelAttribute ::
    forall ap aq bp bq.
    ModelAttribute ap aq bp bq ->
    WModel (BiWholeUpdate (Know aq) (Know ap)) ->
    WModel (BiWholeUpdate (Know bp) (Know bq))
applyModelAttribute mmod = modelBasedModel mmod $ applyStorageLens

applyInverseModelProperty ::
    forall a bp bq.
    (a -> Entity) ->
    ModelProperty a a bq bp ->
    WModel (BiWholeUpdate (Know bp) (Know bq)) ->
    WModel (EntityFiniteSetUpdate a)
applyInverseModelProperty ka mmod = modelBasedModel mmod $ applyInverseStorageLens ka

applyInverseModelPropertySet ::
    forall a b.
    (a -> Entity) ->
    (b -> Entity) ->
    ModelProperty a a b b ->
    WModel (EntityFiniteSetUpdate b) ->
    WModel (EntityFiniteSetUpdate a)
applyInverseModelPropertySet ka kb mmod = modelBasedModel mmod $ applyInverseStorageLensSet ka kb
