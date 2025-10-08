(ns net.sono.cljml.block
  (:require [net.sono.cljml.util :refer [make-proxy-form to-ref-atom]])
  (:import (java.util.function Supplier)
           ))


(defmacro defblock
  [name & {:keys [extends override properties]
           :or   {extends    'net.minecraft.world.level.block.Block
                  properties '(net.minecraft.world.level.block.state.BlockBehaviour$Properties/of)}}]
  `(do
     (let [~(to-ref-atom name) (atom nil)]
       (def ~name
         {:ref ~(to-ref-atom name)
          :register-fn
          (reify Supplier
            (get [~'_]
              (reset! ~(to-ref-atom name)
                      ~(if override
                         (make-proxy-form extends `[~properties] override)
                         `(new ~extends ~properties)
                         ))))}))))

(defmacro defblockentity
  [name & {:keys [extends override]
           :or   {extends  'net.minecraft.world.level.block.entity.BlockEntity
                  override {}}}]
  `(def ~name
     {:type :block-entity-factory
      :create-fn
      (fn [~'type ~'pos ~'state]
        (proxy ['net.minecraft.world.level.block.entity.BlockEntity] [~'type ~'pos ~'state]
          ~@(for [[method-name method-impl] override]
              `(~method-name [~'& ~'args]
                 (apply ~method-impl ~'this ~'args)))))}))

(defmacro defblockentitytype
  [name block-entity-def blocks]
  (let [ref-atom (to-ref-atom name)]
    `(do
       (def ~ref-atom (atom nil))
       (def ~name
         {:ref       ~ref-atom
          :type      :block-entity-type
          :create-fn (:create-fn ~block-entity-def)
          :register-fn
          (reify Supplier
            (get [~'_]
              (let [block-array# (into-array 'net.minecraft.world.level.Block
                                             (map #(deref (:ref %)) ~blocks))
                    type-atom-ref# ~ref-atom
                    builder# ('net.minecraft.world.level.block.BlockEntityType$Builder/of
                               (reify 'net.minecraft.world.level.block.BlockEntityType$BlockEntitySupplier
                                 (create [~'_ ~'pos ~'state]
                                   ((:create-fn ~block-entity-def)
                                    @type-atom-ref# ~'pos ~'state)))
                               block-array#)]
                (reset! ~ref-atom (.build builder# nil)))))}))))

(defmacro defentityblock
  [name block-entity-def & {:keys [extends properties override]
                            :or   {extends    'net.minecraft.world.level.block.BaseEntityBlock
                                   properties '(BlockBehaviour$Properties/of)}}]
  (let [block-ref-atom (to-ref-atom name)
        entity-type-name (symbol (str name "-entity-type"))
        entity-type-ref-atom (to-ref-atom entity-type-name)
        base-overrides {'newBlockEntity
                        `(fn [~'this ~'pos ~'state]
                           ((:create-fn ~block-entity-def)
                            @~entity-type-ref-atom ~'pos ~'state))}
        merged-overrides (merge base-overrides override)]
    `(do
       ;; Create atoms for both block and entity type
       (def ~block-ref-atom (atom nil))
       (def ~entity-type-ref-atom (atom nil))

       ;; Define the block entity type
       (def ~entity-type-name
         {:ref       ~entity-type-ref-atom
          :type      :block-entity-type
          :create-fn (:create-fn ~block-entity-def)
          :register-fn
          (reify Supplier
            (get [~'_]
              (let [block# @~block-ref-atom
                    block-array# (into-array 'net.minecraft.world.level.block.Block [block#])
                    type-atom-ref# ~entity-type-ref-atom
                    builder# ('BlockEntityType$Builder/of
                               (reify 'BlockEntityType$BlockEntitySupplier
                                 (create [~'_ ~'pos ~'state]
                                   ((:create-fn ~block-entity-def)
                                    @type-atom-ref# ~'pos ~'state)))
                               block-array#)]
                (reset! ~entity-type-ref-atom (.build builder# nil)))))})

       ;; Define the entity block
       (def ~name
         {:ref         ~block-ref-atom
          :type        :entity-block
          :entity-type ~entity-type-name
          :register-fn
          (reify Supplier
            (get [~'_]
              (reset! ~block-ref-atom
                      ~(make-proxy-form extends [properties] merged-overrides))))}))))