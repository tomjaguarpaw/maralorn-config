module StatusScript.Warnings (Warning (..), BarDisplay (..), warningSections, warningGroups) where

import Data.Aeson qualified as Aeson
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as Text
import GHC.Generics (Generically (..))
import Optics
import Relude

data BarDisplay = None | Count | Text Text
  deriving stock (Eq, Generic, Show)
  deriving Aeson.ToJSON via (Generically BarDisplay)

data Warning = MkWarning
  { description :: [Text]
  , heading :: Text
  , barDisplay :: BarDisplay
  , group :: Char
  , subgroup :: Maybe Char
  }
  deriving stock (Eq, Generic, Show)
  deriving Aeson.ToJSON via (Generically Warning)

data WarningGroup = MkWarningGroup
  { name :: Char
  , msg :: Maybe Text
  , count :: Int
  }
  deriving stock (Eq, Generic)
  deriving Aeson.ToJSON via (Generically WarningGroup)

warningSections :: [Warning] -> [NonEmpty Warning]
warningSections =
  filter (has (#description % folded))
    >>> NonEmpty.groupBy (on (==) (.heading))

warningGroups :: [Warning] -> [WarningGroup]
warningGroups =
  filter (has (#barDisplay % (#_Count `failing` #_Text % to (const ()))))
    >>> sortOn (.group)
    >>> NonEmpty.groupWith (.group)
    >>> fmap
      ( \group' ->
          MkWarningGroup
            { name = (head group').group
            , count = length group'
            , msg =
                let msgs = group' ^.. (folded % #barDisplay % #_Text)
                 in if null msgs then Nothing else Just $ Text.intercalate " | " msgs
            }
      )
