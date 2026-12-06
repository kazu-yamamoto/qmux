module Network.QMux.Types.Role (
    Role (..),
) where

-- | Which end of the connection.
data Role = Client | Server deriving (Eq, Show)
