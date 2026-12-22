{-# LANGUAGE TemplateHaskell #-}
module Language.C.Inline.FunPtr.Tests where

import qualified Language.C.Inline as C
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Quote as TH
import qualified Test.Hspec as Hspec

spec :: Hspec.Spec
spec = Hspec.it "numbers FFI imports independently of GHC's unique supply" $ do
  let names = $(do
        wrapper <- C.mkFunPtr [t| IO () |]
        _ <- TH.newName "unrelated"
        dynamic <- C.peekFunPtr [t| IO () |]
        direct <- TH.quoteExp C.exp "int { 42 }"
        TH.listE [TH.stringE (TH.nameBase name) | TH.VarE name <- [wrapper, dynamic, direct]])
  names `Hspec.shouldBe` ["inline_c_ffi_0", "inline_c_ffi_1", "inline_c_ffi_2"]
