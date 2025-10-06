(ns net.sono.cljml.item
  (:require [net.sono.cljml.util :refer [make-proxy-form to-ref-atom]])
  (:import (java.util.function Supplier)
           (net.minecraft.world.item Item Item$Properties)))

(defmacro defitem
  [name & {:keys [extends override properties]
           :or   {extends    `Item
                  properties '(Item$Properties.)}}]
  `(do
     (let [~(to-ref-atom name) (atom nil)]
       (def ~name {:ref ~(to-ref-atom name)
                   :register-fn
                   (reify Supplier
                     (get [~'_]
                       (reset! ~(to-ref-atom name)
                               ~(if override
                                  (make-proxy-form extends `[~properties] override)
                                  `(new ~extends ~properties)))))}))))

(defmacro defblockitem
  [name block-def & {:keys [extends override properties]
                     :or   {extends 'net.minecraft.world.item.BlockItem}}]
  (let [props (or properties '(net.minecraft.world.item.Item$Properties.))]
    `(do
       (let [~(to-ref-atom name) (atom nil)]
         (def ~name
           {:ref ~(to-ref-atom name)
            :register-fn
            (reify Supplier
              (get [~'_]
                (reset! ~(to-ref-atom name)
                        ~(if override
                           (make-proxy-form extends `[@(:ref ~block-def) ~props] override)
                           `(new ~extends @(:ref ~block-def) ~props)))))})))))