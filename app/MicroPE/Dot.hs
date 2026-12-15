{-# LANGUAGE OverloadedStrings #-}

-- | Render the heap reachable from a root as a DOT graph.
module MicroPE.Dot (renderDot) where

import Control.Monad.State.Strict
import qualified Data.IntSet as IS
import Data.String (fromString)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as T
import Data.Text.Lazy.Builder (Builder, toLazyText)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr (Ptr(..))
import MicroPE.Node

-- | Preserve heap cells, including sharing, cycles and indirections.
renderDot :: H.Heap -> Ptr -> Either String T.Text
renderDot heap root = render <$> heapDot heap root

-- * DOT Data type

-- | A DOT file is a sequence of DOT statements
data Dot = Dot [Statement]

-- | DOT statements
data Statement
    = Defaults DefaultTarget [Attribute]
    | NodeDef String [Attribute]
    | Edge String String [Attribute]

data DefaultTarget = GraphDefaults | NodeDefaults

-- | Attributes, not exhaustive. Only supports those we've needed
data Attribute
    = Label Text.Text
    | FontName Text.Text
    | Shape Shape
    | FillColor Color
    | Style Style
    | RankDir RankDir
    | Ordering EdgeOrdering
    | NodeSep Double
    | RankSep Double

data Shape = Circle | Box | Diamond | Plaintext
data Color = ApplicationColor | IndirectionColor | PrimitiveColor | LiteralColor | DummyColor
data Style = Filled | FilledDashed | NoStyle
data RankDir = TopToBottom
data EdgeOrdering = Out

-- * Constructing the DOT value

-- | Fully traverse the reachable graph and create a DOT value, to later be
-- rendered as a PNG.
heapDot :: H.Heap -> Ptr -> Either String Dot
heapDot heap root = do
    (_, (_, statements)) <- runStateT (visit root) (IS.empty, [])
    return $ Dot (defaults ++ [Edge "root" (nodeId root) []] ++ reverse statements)
  where
    -- | Recursively visit every node in the graph, emitting DOT statement as we go
    visit :: Ptr -> StateT (IS.IntSet, [Statement]) (Either String) ()
    visit ptr@(Ptr i) = do
        (seen, _) <- get
        unless (IS.member i seen) $ do
            node <- case H.safeLookup ptr heap of
                Nothing -> lift (Left ("unallocated cell: " ++ show ptr))
                Just n -> return n
            modify $ \(visited, output) -> (IS.insert i visited, nodeDef ptr node : output)
            case node of
                App f a -> do
                    emit (edge ptr f "fun")
                    emit (edge ptr a "arg")
                    visit f
                    visit a
                Ind target -> do
                    emit (edge ptr target "")
                    visit target
                _ -> return ()

    emit :: Statement -> StateT (IS.IntSet, [Statement]) (Either String) ()
    emit statement = modify $ \(seen, body) -> (seen, statement : body)

-- | Constant default DOT-meta data used in every rendered graph
defaults :: [Statement]
defaults =
    [ Defaults GraphDefaults [RankDir TopToBottom, Ordering Out, NodeSep 0.5, RankSep 0.7]
    , Defaults NodeDefaults [FontName "monospace", Style Filled]
    , NodeDef "root" [Shape Plaintext, Label "root", Style NoStyle]
    ]

-- | Turn a Ptr into a String, to be used as a name
nodeId :: Ptr -> String
nodeId (Ptr i) = "n" ++ show i

-- | Turn a node into a DOT definition
nodeDef :: Ptr -> Node -> Statement
nodeDef ptr node = NodeDef (nodeId ptr) (attributes node)
  where
    attributes n = case n of
        App _ _ -> [Shape Circle, Label "@", FillColor ApplicationColor]
        Ind _ -> [Shape Diamond, Label "*", FillColor IndirectionColor]
        Lit l -> [Shape Box, Label (Text.pack (renderLit l)), FillColor (colour l)]
        Dummy d -> [Shape Box, Style FilledDashed, FillColor DummyColor, Label (Text.pack ("dummy-" ++ d))]
        Array a -> [Shape Box, FillColor ApplicationColor, Label (Text.pack (show (Array a)))]
    colour (LPrim _) = PrimitiveColor
    colour _ = LiteralColor

-- | Construct an edge between two nodes, with the given label
edge :: Ptr -> Ptr -> String -> Statement
edge from to label = Edge (nodeId from) (nodeId to)
    (if null label then [] else [Label (Text.pack label)])

-- * Rendering

-- | Render a DOT value as Text
render :: Dot -> T.Text
render (Dot statements) = toLazyText $
    "digraph combinator_graph {\n" <> foldMap renderStatement statements <> "}\n"

-- | Render a DOT statement
renderStatement :: Statement -> Builder
renderStatement statement = "  " <> case statement of
    Defaults kind attrs -> renderDefaultTarget kind <> renderAttributes attrs <> ";\n"
    NodeDef name attrs -> quoted name <> renderAttributes attrs <> ";\n"
    Edge from to attrs -> quoted from <> " -> " <> quoted to <> renderAttributes attrs <> ";\n"

-- | Render a list of attributes, enclosing them within [ ]
renderAttributes :: [Attribute] -> Builder
renderAttributes [] = mempty
renderAttributes attrs = " [" <> go attrs <> "]"
  where
    go [] = mempty
    go [a] = renderAttribute a
    go (a : rest) = renderAttribute a <> ", " <> go rest

-- | Render the target
renderDefaultTarget :: DefaultTarget -> Builder
renderDefaultTarget GraphDefaults = "graph"
renderDefaultTarget NodeDefaults = "node"

-- | Render an attribute, which has a name and a value
renderAttribute :: Attribute -> Builder
renderAttribute attribute = fromString name <> "=" <> quoted value
  where
    (name, value) = case attribute of
        Label t -> ("label", Text.unpack t)
        FontName t -> ("fontname", Text.unpack t)
        Shape s -> ("shape", case s of
            Circle -> "circle"
            Box -> "box"
            Diamond -> "diamond"
            Plaintext -> "plaintext")
        FillColor c -> ("fillcolor", case c of
            ApplicationColor -> "#E8F1FF"
            IndirectionColor -> "#DFF5F5"
            PrimitiveColor -> "#DFF5EA"
            LiteralColor -> "#FFF3D6"
            DummyColor -> "#F1E8FF")
        Style s -> ("style", case s of
            Filled -> "filled"
            FilledDashed -> "filled,dashed"
            NoStyle -> "")
        RankDir TopToBottom -> ("rankdir", "TB")
        Ordering Out -> ("ordering", "out")
        NodeSep n -> ("nodesep", show n)
        RankSep n -> ("ranksep", show n)

-- DOT quoted strings use backslashes for both escapes and substitutions.
quoted :: String -> Builder
quoted s = "\"" <> foldMap escape s <> "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape c = fromString [c]
