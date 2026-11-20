-- Author: Carter Schonwald. Presentation names are not binding identity.
module PprNames (Hints, Names, NameError(..), allocate, lookupName, identifier) where
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.RAList as R
import Data.Char (isAsciiLower,isAsciiUpper,ord)
import Data.Word (Word64)
import Numeric (showHex)
import Control.Monad (foldM,unless)

type Hints key = M.Map key String
-- A level records insertion depth. The persistent RAList is newest first;
-- translate level to index at lookup. This is the printer table, not C scope.
data Names key = Names Word64 (R.RAList String) (M.Map key Word64)
data NameError key = DuplicateBinder key | UnboundReference key
                   | ExhaustedNames | InvalidNameIndex deriving (Eq,Show)

identifier :: String -> String
identifier []="value"
identifier s@(first:_)=prefix++concatMap escape s where
  letter c=isAsciiLower c || isAsciiUpper c || c=='_'
  prefix=if letter first then "" else "name_"
  escape c | letter c || (c>='0' && c<='9')=[c]
           | otherwise="_u"++showHex(ord c)"_"

allocate :: Ord key => S.Set String -> [(key,String)] -> Either (NameError key) (Names key)
allocate reserved requested=do
  (depth,values,levels,_,_)<-foldM add(0,R.Nil,M.empty,reserved,M.empty)requests
  pure(Names depth values levels)
  where
    requests=[(v,identifier hint) | (v,hint)<-requested]
    -- Do not steal a later binder's natural hint when suffixing an earlier one.
    natural=S.fromList(map snd requests)
    add(depth,values,levels,used,counters)(v,hint)=do
      unless(M.notMember v levels)(Left(DuplicateBinder v))
      unless(depth<maxBound)(Left ExhaustedNames)
      let search n=
            let proposal=hint++"_"++show n
            in if S.member proposal used || S.member proposal natural then search(n+1) else (proposal,n+1)
          start=M.findWithDefault(1::Integer)hint counters
          (name,next)=if S.notMember hint used then (hint,start) else search start
      pure(depth+1,R.cons name values,M.insert v depth levels,S.insert name used,M.insert hint next counters)

lookupName :: Ord key => Names key -> key -> Either (NameError key) String
lookupName(Names depth values levels)v=do
  level<-maybe(Left(UnboundReference v))Right(M.lookup v levels)
  unless(level<depth)(Left InvalidNameIndex)
  maybe(Left InvalidNameIndex)Right(R.lookup values(depth-level-1))
