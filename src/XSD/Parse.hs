{-# LANGUAGE OverloadedStrings #-}

-- | Re-exports 'parseSchema' from "XSD.BootstrapSchema".
--
-- This module exists for backwards compatibility.
module XSD.Parse
  ( parseSchema
  ) where

import XSD.BootstrapSchema (parseSchema)
