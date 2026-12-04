{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Text.Decker.Filter.Select (filterSelectedSlides, dropSolutionBlocks, dropSolutionContent, chattyContent, publishingUpcoming) where

import Relude
import Data.List.Split (keepDelimsL, split, whenElt)
import Text.Pandoc ( Pandoc(Pandoc), Block(..), Inline(..) )
import Text.Pandoc.Walk (walk)
import Text.Decker.Filter.Monad (Filter)
import Text.Decker.Filter.Slide (fromSlides, toSlides, Slide (Slide), hasClass, header, isBoxDelim)
import Text.Decker.Internal.Meta (lookupMeta)
import Text.Decker.Internal.MetaExtra (isLectureMode)
import Control.Lens ((^.))
import Text.Pandoc.Definition (Meta)
import Text.Decker.Internal.Common (Decker)

filterSelectedSlides :: Pandoc -> Filter Pandoc
filterSelectedSlides pandoc@(Pandoc meta blocks) =
    return $ if publishingUpcoming meta
        then Pandoc meta (dropSolutionSlides blocks)
        else pandoc

publishingUpcoming meta =
    isLectureMode meta &&
    (lookupMeta "lecture.status" meta :: Maybe Text) == Just "upcoming"

dropSolutionSlides :: [Block] -> [Block]
dropSolutionSlides blocks = fromSlides $ filter notSolution $ toSlides blocks

dropSolutionBlocks  :: Meta -> Slide -> Decker Slide
dropSolutionBlocks meta slide@(Slide header body dir) =
    return $ if publishingUpcoming meta
        then Slide header (filter notSolutionBlock body) dir
        else slide
    where
        notSolutionBlock (Div (_,cls,_) body) | "box" `elem` cls = "solution" `notElem` cls
        notSolutionBlock _ = True

notSolution :: Slide -> Bool
notSolution slide =
    case slide ^. header of
        Just (Header 1 (_, cls, _) _) -> "solution" `notElem` cls
        _ -> True

-- | Pure filter for the chatty markdown that is synced to the vector store.
-- Chatty answers students, so the agent sees what students can see: content of
-- decks, handouts and pages (classes @deck@ and @handout@) and speaker notes,
-- which are part of the published deck HTML. It must not see author-only
-- content:
--
-- * Everything with class @comment@: slides (level-1 headers), boxes (level-2
--   headers), fenced code blocks, divs and spans. Decks and handouts drop the
--   slides, boxes and code blocks, too. Pages keep commented headers, but the
--   author's intent is the same, so they are dropped here regardless.
-- * Solution slides and boxes of upcoming lectures, see 'dropSolutionContent'.
--
-- The filter works on the raw source blocks, so the result is still clean
-- Markdown in the shape the author wrote it.
chattyContent :: Meta -> Pandoc -> Pandoc
chattyContent decisionMeta = dropComments . dropSolutionContent decisionMeta

-- | Drops all content with class @comment@, see 'chattyContent'.
dropComments :: Pandoc -> Pandoc
dropComments (Pandoc meta blocks) =
    walk dropInlines $ walk dropBlocks $ Pandoc meta (dropSections (hasClass "comment") blocks)
    where
        dropBlocks :: [Block] -> [Block]
        dropBlocks = filter (not . commentBlock)
        commentBlock (CodeBlock (_, cls, _) _) = "comment" `elem` cls
        commentBlock (Div (_, cls, _) _) = "comment" `elem` cls
        commentBlock _ = False
        dropInlines :: [Inline] -> [Inline]
        dropInlines = filter (not . commentSpan)
        commentSpan (Span (_, cls, _) _) = "comment" `elem` cls
        commentSpan _ = False

-- | Publishing filter for the chatty markdown. When an upcoming lecture is
-- being published (see 'publishingUpcoming'), drops solution slides (level-1
-- headers with class @solution@) and solution boxes (the level-2 header
-- carrying class @solution@ together with all of its content up to the next
-- box). This mirrors the filtering applied to the HTML slide output. The
-- decision is taken on @decisionMeta@ (the merged global+document meta) while
-- the document's own meta is preserved in the result.
dropSolutionContent :: Meta -> Pandoc -> Pandoc
dropSolutionContent decisionMeta pandoc@(Pandoc meta blocks)
    | publishingUpcoming decisionMeta =
        Pandoc meta (dropSections (hasClass "solution") blocks)
    | otherwise = pandoc

-- | Drops the slides and boxes whose header matches. Slides and boxes are
-- delimited the same way as in 'toSlides' and 'wrapBoxes': a slide starts at a
-- level-1 header or a horizontal rule (its header is the first header after
-- the rules), a box starts at a level-2 header within a slide. Unlike a round
-- trip through 'toSlides' and 'fromSlides', all kept blocks stay as they are
-- (notes slides are not turned into raw HTML asides, no rules are added).
dropSections :: (Block -> Bool) -> [Block] -> [Block]
dropSections dropped = concatMap slide . split (keepDelimsL $ whenElt isSlideSeparator)
    where
        slide chunk =
            case span (== HorizontalRule) chunk of
                (_, hdr@Header {} : _) | dropped hdr -> []
                (rules, hdr@Header {} : body) -> rules <> [hdr] <> boxes body
                (rules, body) -> rules <> boxes body
        boxes = concat . filter (not . droppedBox) . split (keepDelimsL $ whenElt isBoxDelim)
        droppedBox (hdr : _) = isBoxDelim hdr && dropped hdr
        droppedBox [] = False
        isSlideSeparator (Header 1 _ _) = True
        isSlideSeparator HorizontalRule = True
        isSlideSeparator _ = False
