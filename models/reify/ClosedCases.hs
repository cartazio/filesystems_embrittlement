{-# LANGUAGE TemplateHaskell #-}
-- Author: Carter Schonwald. A named, payload-erasing, finite OR of real
-- constructors. Membership is supplied explicitly; never infer "the rest".
module ClosedCases (closedCases) where
import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as S
import Language.Haskell.TH

-- Generate COMPLETE group, followed by *every current nonmember*. Extending
-- the ADT therefore changes the coverage evidence, never group membership.
-- Intended for ordinary algebraic types with no refined constructor results.
closedCases :: String -> Name -> NonEmpty Name -> Q [Dec]
closedCases spelling owner frozen = do
  TyConI (DataD _ _ params _ cons _) <- reify owner
  universe <- traverse conName cons
  let members=NE.toList frozen
      chosen=S.fromList members
      group=mkName spelling
      rest=filter (not . flip S.member chosen) universe
      signature=ForallT (map specified params) [] (foldl AppT (ConT owner) (map var params))
  unless (length members==S.size chosen && chosen `S.isSubsetOf` S.fromList universe)
    (fail (spelling++": expected distinct real constructors of "++show owner))
  pure [PatSynSigD group signature,
        PatSynD group (PrefixPatSyn []) Unidir (OrP (fmap (\n->RecP n []) frozen)),
        PragmaD (CompleteP (group:rest) (Just owner))]
  where
    conName (NormalC n _) = pure n
    conName (RecC n _) = pure n
    conName (InfixC _ n _) = pure n
    conName (ForallC _ _ _) = fail "closedCases: quantified constructor"
    conName (GadtC _ _ _) = fail "closedCases: refined constructor"
    conName (RecGadtC _ _ _) = fail "closedCases: refined record constructor"
    var (PlainTV n _) = VarT n
    var (KindedTV n _ _) = VarT n
    specified (PlainTV n _) = PlainTV n SpecifiedSpec
    specified (KindedTV n _ k) = KindedTV n SpecifiedSpec k
