{-# LANGUAGE OverloadedStrings #-}
module Tests.Writers.AsciiDoc (tests) where

import Data.Text (unpack)
import Test.Tasty
import Tests.Helpers
import Text.Pandoc
import Text.Pandoc.Arbitrary ()
import Text.Pandoc.Builder

asciidoc :: (ToPandoc a) => a -> String
asciidoc = unpack . purely (writeAsciiDocLegacy def) . toPandoc

asciidoctor :: (ToPandoc a) => a -> String
asciidoctor = unpack . purely (writeAsciiDoc def) . toPandoc

testAsciidoc :: (ToString a, ToPandoc a)
             => String
             -> (a, String)
             -> TestTree
testAsciidoc = test asciidoc

testAsciidoctor :: (ToString a, ToPandoc a)
             => String
             -> (a, String)
             -> TestTree
testAsciidoctor = test asciidoctor

tests :: [TestTree]
tests = [ testGroup "emphasis"
          [ testAsciidoc "emph word before" $
               para (text "foo" <> emph (text "bar")) =?>
                 "foo__bar__"
          , testAsciidoc "emph word after" $
               para (emph (text "foo") <> text "bar") =?>
                 "__foo__bar"
          , testAsciidoc "emph quoted" $
               para (doubleQuoted (emph (text "foo"))) =?>
                 "``_foo_''"
          , testAsciidoc "strong word before" $
               para (text "foo" <> strong (text "bar")) =?>
                 "foo**bar**"
          , testAsciidoc "strong word after" $
               para (strong (text "foo") <> text "bar") =?>
                 "**foo**bar"
          , testAsciidoc "strong quoted" $
               para (singleQuoted (strong (text "foo"))) =?>
                 "`*foo*'"
          , testAsciidoctor "emph between words" $
               para (emph "E" <> "a" <> emph "F") =?>
                 "__E__a__F__"
          , testAsciidoctor "emph after word following punctuation" $
               para (emph "E" <> ".a" <> emph "F") =?>
                 "_E_.a__F__"
          , testAsciidoctor "emph after two adjacent Str" $
               Pandoc nullMeta [Para [Str "a", Str "b", Emph [Str "F"]]] =?>
                 "ab__F__"
          , testAsciidoctor "emph after semicolon" $
               para ("a;" <> emph "F") =?>
                 "a;__F__"
          , testAsciidoctor "emph after colon" $
               para ("a:" <> emph "F") =?>
                 "a:__F__"
          , testAsciidoctor "emph after closing brace" $
               para ("a}" <> emph "F") =?>
                 "a}__F__"
          , testAsciidoctor "emph after ampersand" $
               para ("a&" <> emph "F") =?>
                 "a&__F__"
          , testAsciidoctor "strong after semicolon" $
               para ("a;" <> strong "F") =?>
                 "a;**F**"
          , testAsciidoctor "span after semicolon" $
               para ("a;" <> spanWith ("q",[],[]) "F") =?>
                 "a;[#q]##F##"
          , testAsciidoctor "emph after period" $
               para ("a." <> emph "F") =?>
                 "a._F_"
          , testAsciidoctor "emph after double quote" $
               para ("a\"" <> emph "F") =?>
                 "a\"_F_"
          , testAsciidoctor "strong before emph" $
               para (strong "E" <> emph "F") =?>
                 "**E**_F_"
          , testAsciidoctor "emph before strong" $
               para (emph "E" <> strong "F") =?>
                 "_E_**F**"
          , testAsciidoctor "strong inside emph before word" $
               para (emph (strong "x" <> "y")) =?>
                 "_**x**y_"
          , testAsciidoctor "strong at start of emph" $
               para (emph (strong "x" <> space <> "y")) =?>
                 "_**x** y_"
          , testAsciidoctor "strong at end of emph" $
               para (emph ("y" <> space <> strong "x")) =?>
                 "_y **x**_"
          , testAsciidoctor "emph inside plain span after word" $
               para ("a" <> spanWith nullAttr (emph "F")) =?>
                 "a__F__"
          , testAsciidoctor "strikeout between words" $
               para ("a" <> strikeout "x" <> "b") =?>
                 "a[line-through]##x##b"
          , testAsciidoctor "line break at end of strong" $
               para ("x" <> strong ("a" <> linebreak) <> "y") =?>
                 "x**a** +\ny"
          , testAsciidoctor "line break at end of emph" $
               para ("x" <> space <> emph ("a" <> linebreak) <> "y") =?>
                 "x _a_ +\ny"
          , testAsciidoctor "line break at end of strikeout" $
               para ("x" <> space <> strikeout ("a" <> linebreak) <> "y") =?>
                 "x [line-through]#a# +\ny"
          , testAsciidoctor "line break at end of nested marks" $
               para ("x" <> space <> strong (emph ("a" <> linebreak)) <> "y") =?>
                 "x *_a_* +\ny"
          , testAsciidoctor "superscript containing only a line break" $
               para ("text" <> superscript linebreak <> "more") =?>
                 "text +\nmore"
          , testAsciidoctor "line break at end of highlighted text" $
               para ("x" <> space <> spanWith ("",["mark"],[]) ("a" <> linebreak)
                      <> space <> "y") =?>
                 "x #a# +\ny"
          , testAsciidoctor "line break at end of span with identifier" $
               para ("x" <> space <> spanWith ("q",[],[]) ("a" <> linebreak)
                      <> space <> "y") =?>
                 "x [#q]#a# +\ny"
          , testAsciidoctor "line break at end of double quotes" $
               para ("x" <> space <> doubleQuoted ("a" <> linebreak) <> "y") =?>
                 "x \"`a`\" +\ny"
          , testAsciidoctor "line break at end of single quotes" $
               para ("x" <> space <> singleQuoted ("a" <> linebreak)
                      <> space <> "y") =?>
                 "x '`a`' +\ny"
          , testAsciidoctor "line break at end of link text stays inside" $
               para ("x" <> space <> link "u" "" ("a" <> linebreak)
                      <> space <> "y") =?>
                 "x link:u[a +\n] y"
          , testAsciidoctor "space in superscript" $
               para ("x" <> superscript ("a" <> space <> "b") <> " y") =?>
                 "x^a\160b^ y"
          , testAsciidoctor "space in subscript" $
               para ("x" <> subscript ("a" <> space <> "b") <> " y") =?>
                 "x~a\160b~ y"
          , testAsciidoctor "strong inside strong" $
               para ("x" <> strong (strong "y") <> "z") =?>
                 "x**y**z"
          , testAsciidoctor "emph inside emph" $
               para ("x" <> emph (emph "y") <> "z") =?>
                 "x__y__z"
          , testAsciidoctor "strong inside strong inside emph" $
               para ("x" <> emph (strong (strong "y")) <> "z") =?>
                 "x**_y_**z"
          , testAsciidoctor "three levels of strong and emph" $
               para ("x" <> emph (strong (strong (strong "y"))) <> "z") =?>
                 "x**_y_**z"
          , testAsciidoctor "strong inside strong between spaces" $
               para ("x" <> space <> strong ("a" <> strong "y") <> space <> "z") =?>
                 "x *ay* z"
          ]
        , testGroup "nested # marks"
          [ testAsciidoctor "highlight inside strikeout, letters around" $
               para ("x" <> strikeout (spanWith ("",["mark"],[]) "a") <> "y") =?>
                 "x[line-through]##pass:[]#a#pass:[]##y"
          , testAsciidoctor "highlight inside strikeout, spaces around" $
               para ("x" <> space <> strikeout (spanWith ("",["mark"],[]) "a")
                     <> space <> "y") =?>
                 "x [line-through]#{empty}##a### y"
          , testAsciidoctor "underline inside strikeout, spaces around" $
               para ("x" <> space <> strikeout (underline "a") <> space <> "y") =?>
                 "x [line-through]#[.underline]##a### y"
          , testAsciidoctor "underline inside strikeout, letters around" $
               para ("x" <> strikeout ("b" <> underline "a" <> "c") <> "y") =?>
                 "x[line-through]##bpass:[][.underline]#a#pass:[]c##y"
          , testAsciidoctor "underline between spaces inside strikeout" $
               para ("x" <> space <> strikeout ("b" <> space <> underline "a"
                     <> space <> "c") <> space <> "y") =?>
                 "x [line-through]#b [.underline]##a## c# y"
          , testAsciidoctor "span at end of highlight" $
               para ("x" <> spanWith ("",["mark"],[])
                       ("b" <> space <> spanWith ("",["c"],[]) "a") <> "y") =?>
                 "x##b [.c]#a#pass:[]##y"
          , testAsciidoctor "emph next to inner mark" $
               para ("x" <> strikeout (emph "e" <> spanWith ("",["mark"],[]) "a")
                     <> "y") =?>
                 "x[line-through]##__e__pass:[]#a#pass:[]##y"
          , testAsciidoctor "underline with line break inside strikeout" $
               para ("x" <> strikeout (underline ("a" <> linebreak)) <> "y") =?>
                 "x[line-through]##[.underline]#a#pass:[]## +\ny"
          ]
        , testGroup "blocks"
          [ testAsciidoc "code block without line numbers" $
               codeBlockWith ("", [ "haskell" ], []) "foo" =?> unlines
                                           [ "[source,haskell]"
                                           , "----"
                                           , "foo"
                                           , "----"
                                           ]
          , testAsciidoc "code block with line numbers" $
               codeBlockWith ("", [ "haskell", "numberLines" ], []) "foo" =?> unlines
                                           [ "[source%linesnum,haskell]"
                                           , "----"
                                           , "foo"
                                           , "----"
                                           ]
          , testAsciidoc "sidebar block" $
               divWith ("sidebar_id", ["sidebar"], [])
                                           (divWith ("", ["title"], [])
                                           (plain "Sidebar Title")
                                           <> para "Sidebar paragraph"
                                           ) =?> unlines
                                           [ "[[sidebar_id]]"
                                           , "[SIDEBAR]"
                                           , ".Sidebar Title"
                                           , "****"
                                           , "Sidebar paragraph"
                                           , "****"
                                           ]
          ]
        , testGroup "tables"
          [ testAsciidoc "empty cells" $
               simpleTable [] [[mempty],[mempty]] =?> unlines
                                           [ "[cols=\"\",]"
                                           , "|==="
                                           , "|"
                                           , "|"
                                           , "|==="
                                           ]
          , test asciidoc "multiblock cells" $
               simpleTable [] [[para (text "Para 1") <> para (text "Para 2")]]
                                           =?> unlines
                                           [ "[cols=\"\",]"
                                           , "|==="
                                           , "a|"
                                           , "Para 1"
                                           , ""
                                           , "Para 2"
                                           , ""
                                           , "|==="
                                           ]
          ]
        , testGroup "lists"
          [ testAsciidoctor "bullet task list" $
               bulletList [plain "☐ a", plain "☒ b"] =?> unlines
                                           [ "* [ ] a"
                                           , "* [x] b"
                                           ]
          ]
        ]
