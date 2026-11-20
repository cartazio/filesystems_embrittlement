-- Author: Carter Schonwald. Concrete little-endian octet objects. Span
-- updates are sequential value semantics, not a claim about atomic accesses.
module CObjectBytes (Memory, Reference(..), empty, allocate, contents, member,
                     loadInteger, storeInteger) where
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Bits ((.&.), (.|.), complement)
import Control.Monad (unless)
import CRecordLayout (View(..))

newtype ObjectId = ObjectId Integer deriving (Eq,Ord,Show)
-- An ordinary pointer has a byte offset. A selected field is an lvalue, not
-- a C pointer to a bit. Taking its address explicitly yields Address.
data Reference = Address ObjectId Integer
               | Selected ObjectId Integer Integer (Maybe Integer) Bool
               deriving (Eq,Show)
data Object = Object Integer B.ByteString
data Memory = Memory Integer (M.Map ObjectId Object)
empty :: Memory
empty = Memory 0 M.empty

allocate :: Integer -> B.ByteString -> Memory -> Either String (Reference,Memory)
allocate align bytes (Memory fresh m) = do
  unless (align>0 && (align .&. (align-1))==0) (Left "invalid allocation alignment")
  let k=ObjectId fresh
  pure (Address k 0,Memory (fresh+1) (M.insert k (Object align bytes) m))

object :: Memory -> ObjectId -> Either String Object
object (Memory _ m) k = maybe (Left "unknown allocation") Right (M.lookup k m)
contents :: Memory -> Reference -> Either String B.ByteString
contents h (Address k 0) = do Object _ b <- object h k; pure b
contents _ _ = Left "expected allocation base"
inBounds :: B.ByteString -> Integer -> Integer -> Either String ()
inBounds bytes start width = unless
  (start>=0 && width>=0 && start+width<=8*toInteger (B.length bytes)) (Left "out of bounds")
aligned :: Integer -> Integer -> Integer -> Either String ()
aligned base off need = unless (need>0 && base `mod` need==0 && off `mod` need==0)
                               (Left "insufficient pointer alignment")

member :: Memory -> Bool -> Bool -> View -> Reference -> Either String Reference
member h asAddress signed v ref = do
  (k,base) <- case ref of
    Address k off -> do
      Object a _ <- object h k
      aligned a off (recordAlign v)
      pure (k,8*off)
    Selected k off size Nothing _ | size==recordBytes v -> pure (k,off)
    _ -> Left "member of non-record storage"
  Object _ bytes <- object h k
  inBounds bytes base (8*recordBytes v)
  let pos=base+bitOffset v
      width=maybe (8*typeBytes v) id (bitWidth v)
  unless (bitOffset v>=0 && width>0 && bitOffset v+width<=8*recordBytes v) (Left "field outside record")
  if not asAddress then pure (Selected k pos (typeBytes v) (bitWidth v) signed) else do
    unless (bitWidth v==Nothing && pos `mod` 8==0) (Left "field has no byte address")
    pure (Address k (pos `div` 8))

-- These scalar size/alignment rules are scoped to x86_64-linux-gnu.
spanOf :: Integer -> Memory -> Reference -> Either String (ObjectId,Integer,Integer,Bool)
spanOf bits h ref = do
  unless (bits `elem` [1,8,16,32,64]) (Left "unsupported scalar width")
  let n=(bits+7) `div` 8
  (k,pos,width,sg) <- case ref of
    Address k off -> do
      Object a _ <- object h k
      aligned a off n
      pure (k,8*off,8*n,False)
    Selected k pos bytes width sg -> do
      unless (bytes==n) (Left "access disagrees with field type size")
      pure (k,pos,maybe (8*n) id width,sg && width/=Nothing)
  Object _ bytes <- object h k
  unless (width>0 && width<=8*n) (Left "invalid scalar bit-field width")
  inBounds bytes pos width
  pure (k,pos,width,sg)

slice :: Integer -> Integer -> B.ByteString -> (B.ByteString,B.ByteString,B.ByteString)
slice pos width bytes = (a,b,c) where
  (a,rest)=B.splitAt (fromInteger (pos `div` 8)) bytes
  (b,c)=B.splitAt (fromInteger ((pos `mod` 8+width+7) `div` 8)) rest
decode :: B.ByteString -> Integer
decode = B.foldr (\byte n -> toInteger byte + 256*n) 0
extend :: Bool -> Integer -> Integer -> Integer
extend sg w n | sg && n>=2^(w-1) = n-2^w
              | otherwise = n
loadInteger :: Integer -> Reference -> Memory -> Either String Integer
loadInteger bits ref h = do
  (k,pos,w,sg) <- spanOf bits h ref
  Object _ bytes <- object h k
  let (_,part,_)=slice pos w bytes
  pure (extend sg w ((decode part `div` 2^(pos `mod` 8)) `mod` 2^w))
storeInteger :: Integer -> Reference -> Integer -> Memory -> Either String (Integer,Memory)
storeInteger bits ref val h@(Memory fresh m) = do
  (k,pos,w,sg) <- spanOf bits h ref
  Object a bytes <- object h k
  let (prefix,part,suffix)=slice pos w bytes
      scale=2^(pos `mod` 8)
      narrowed=val `mod` 2^w
      new=(decode part .&. complement ((2^w-1)*scale)) .|. (narrowed*scale)
      replacement=B.pack [fromInteger (new `div` (256^i)) | i<-[0..B.length part-1]]
      updated=Object a (B.concat [prefix,replacement,suffix])
  pure (extend sg w narrowed,Memory fresh (M.insert k updated m))
