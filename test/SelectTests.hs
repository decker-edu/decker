module SelectTests (selectTests) where

import Data.Text (Text)
import Test.Hspec
import Text.Decker.Filter.Select (chattyContent, dropSolutionContent)
import Text.Decker.Internal.Meta (addMetaKeyValue)
import Text.Pandoc.Definition
import Text.Pandoc.Walk (query)

upcomingMeta :: Meta
upcomingMeta =
  addMetaKeyValue "lecture.publish" ("yes" :: Text) $
    addMetaKeyValue "lecture.status" ("upcoming" :: Text) nullMeta

doneMeta :: Meta
doneMeta =
  addMetaKeyValue "lecture.publish" ("yes" :: Text) $
    addMetaKeyValue "lecture.status" ("done" :: Text) nullMeta

-- A deck with a solution box (level-2 header + content) and a solution slide
-- (level-1 header), plus regular content.
sampleBlocks :: [Block]
sampleBlocks =
  [ Header 1 ("", [], []) [Str "SlideA"],
    Header 2 ("", ["solution"], []) [Str "SolBox"],
    Para [Str "secret-box"],
    Header 2 ("", [], []) [Str "NormalBox"],
    Para [Str "public-box"],
    Header 1 ("", ["solution"], []) [Str "SolSlide"],
    Para [Str "secret-slide"],
    Header 1 ("", [], []) [Str "SlideB"]
  ]

-- Author-only (.comment) content at every level, next to content for decks,
-- handouts and speaker notes, which Chatty may see.
commentBlocks :: [Block]
commentBlocks =
  [ Header 1 ("", [], []) [Str "SlideA"],
    Para [Str "visible", Space, Span ("", ["comment"], []) [Str "secret-span"]],
    CodeBlock ("", ["comment"], []) "secret-code",
    Div ("", ["comment"], []) [Para [Str "secret-div"]],
    Header 2 ("", ["comment"], []) [Str "CommentBox"],
    Para [Str "secret-box"],
    Header 2 ("", ["handout"], []) [Str "HandoutBox"],
    Para [Str "handout-box"],
    Header 2 ("", ["notes"], []) [Str "NotesBox"],
    Para [Str "notes-box"],
    Header 1 ("", ["comment"], []) [Str "CommentSlide"],
    Para [Str "secret-slide"],
    HorizontalRule,
    Header 2 ("", ["comment"], []) [Str "CommentRuleSlide"],
    Para [Str "secret-rule-slide"],
    Header 1 ("", ["notes"], []) [Str "NotesSlide"],
    Para [Str "notes-slide"],
    Header 1 ("", ["deck"], []) [Str "DeckSlide"],
    Div ("", ["columns"], []) [CodeBlock ("", ["comment"], []) "secret-nested"]
  ]

strings :: Pandoc -> [Text]
strings = query f
  where
    f (Str s) = [s]
    f _ = []

code :: Pandoc -> [Text]
code = query f
  where
    f (CodeBlock _ c) = [c]
    f _ = []

selectTests :: SpecWith ()
selectTests = do
  describe "dropSolutionContent" $ do
    it "drops solution slides and boxes when publishing an upcoming lecture" $ do
      let out = strings (dropSolutionContent upcomingMeta (Pandoc nullMeta sampleBlocks))
      out `shouldSatisfy` notElem "secret-box"
      out `shouldSatisfy` notElem "SolSlide"
      out `shouldSatisfy` notElem "secret-slide"
      out `shouldSatisfy` elem "SlideA"
      out `shouldSatisfy` elem "NormalBox"
      out `shouldSatisfy` elem "public-box"
      out `shouldSatisfy` elem "SlideB"
    it "keeps all content for a done lecture" $ do
      let out = strings (dropSolutionContent doneMeta (Pandoc nullMeta sampleBlocks))
      out `shouldSatisfy` elem "secret-box"
      out `shouldSatisfy` elem "SolSlide"
      out `shouldSatisfy` elem "secret-slide"
    it "keeps all content when not publishing (no lecture.publish)" $ do
      let out = strings (dropSolutionContent nullMeta (Pandoc nullMeta sampleBlocks))
      out `shouldSatisfy` elem "secret-box"
      out `shouldSatisfy` elem "SolSlide"
      out `shouldSatisfy` elem "secret-slide"
  describe "chattyContent" $ do
    let pandoc = chattyContent nullMeta (Pandoc nullMeta commentBlocks)
        out = strings pandoc
    it "drops .comment slides, boxes, code blocks, divs and spans" $ do
      out `shouldSatisfy` notElem "secret-span"
      out `shouldSatisfy` notElem "secret-div"
      out `shouldSatisfy` notElem "CommentBox"
      out `shouldSatisfy` notElem "secret-box"
      out `shouldSatisfy` notElem "CommentSlide"
      out `shouldSatisfy` notElem "secret-slide"
      out `shouldSatisfy` notElem "CommentRuleSlide"
      out `shouldSatisfy` notElem "secret-rule-slide"
      code pandoc `shouldBe` []
    it "keeps deck, handout and notes content" $ do
      out `shouldSatisfy` elem "SlideA"
      out `shouldSatisfy` elem "visible"
      out `shouldSatisfy` elem "handout-box"
      out `shouldSatisfy` elem "notes-box"
      out `shouldSatisfy` elem "NotesSlide"
      out `shouldSatisfy` elem "notes-slide"
      out `shouldSatisfy` elem "DeckSlide"
    it "leaves notes slides as Markdown headers" $ do
      let Pandoc _ blocks = chattyContent upcomingMeta (Pandoc nullMeta commentBlocks)
      blocks `shouldSatisfy` elem (Header 1 ("", ["notes"], []) [Str "NotesSlide"])
      blocks `shouldSatisfy` all (not . isRaw)
    it "also drops solutions of upcoming lectures" $ do
      let solOut = strings (chattyContent upcomingMeta (Pandoc nullMeta sampleBlocks))
      solOut `shouldSatisfy` notElem "secret-box"
      solOut `shouldSatisfy` notElem "secret-slide"
      solOut `shouldSatisfy` elem "public-box"
  where
    isRaw RawBlock {} = True
    isRaw _ = False
