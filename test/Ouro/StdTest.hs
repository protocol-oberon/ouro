module Ouro.StdTest
( base
, time
, vocab
, object
, actor
, provenance
, exhibition
, digital
, document
, everyModule
) where

import           Data.Text (Text)
import qualified Data.Text as T
import           Hedgehog
import           Utils     (compilesToJSON, compilesWithoutWarnings, failsWith,
                            importsFailIn)


-- A program that imports every module of linked-art
withStd :: Text -> Text
withStd src = "import linked_art\nimport linked_art/base\nimport linked_art/vocab\nimport linked_art/time\nimport linked_art/object\nimport linked_art/actor\n"
           <> "import linked_art/provenance\nimport linked_art/exhibition\nimport linked_art/digital\n" <> src

stdToJSON :: Text -> Text -> Property
stdToJSON src = compilesToJSON (withStd src)

stdFailsWith :: Text -> Text -> Property
stdFailsWith message src = failsWith message (withStd src)

-- A node's classifications read by binders: image cannot read classified_as, a key spelt as a
-- value's name, which it translates and then finds nowhere (gap 79)
classified :: Text
classified = "import std/array\n"
          <> "let kinds r =\n  r | Record classified_as ↦ ?cs .. = cs\n    | otherwise = [ ]\n"
          <> "let kinds_of xs = array/unions (map xs kinds)\n"
          <> "let labels_of xs = map xs (fn c => (c | Record _label ↦ ?l .. = l | otherwise = \"\"))\n"
          <> "let ids_of xs = map xs (fn c => (c | Record id ↦ ?i .. = i | otherwise = \"\"))\n"

-- A document of these lines
doc' :: [Text] -> Text
doc' items = "let g : Document =\n" <> T.concat [ "  " <> item <> "\n" | item <- items ]


-- linked-art/base: Linked Art's base patterns. Every function takes values and builds a node; a
-- record is a literal, or is threaded through with and adjoin, which the language provides.
base :: Group
base = Group "linked-art/base: Linked Art's base patterns"
    [ -- Entities from the Getty vocabularies
      ("aat builds a Getty AAT Type",              stdToJSON "let g : Document =\n  base/aat \"300033618\" \"Painting\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300033618\", \"type\": \"Type\", \"_label\": \"Painting\"}")
    , ("tgn builds a Getty TGN Place",             stdToJSON "let g : Document =\n  base/tgn \"7006952\" \"Amsterdam\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/tgn/7006952\", \"type\": \"Place\", \"_label\": \"Amsterdam\"}")
    , ("ulan builds a Person or a Group",          stdToJSON "let g : Document =\n  p = base/ulan \"500010363\" \"Person\" \"Manet\"\n  g = base/ulan \"500115988\" \"Group\" \"Getty Museum\"\n"
                                                             "{\"p\": {\"id\": \"http://vocab.getty.edu/ulan/500010363\", \"type\": \"Person\", \"_label\": \"Manet\"}, \"g\": {\"id\": \"http://vocab.getty.edu/ulan/500115988\", \"type\": \"Group\", \"_label\": \"Getty Museum\"}}")
    , ("language builds a Language",               stdToJSON "let g : Document =\n  base/language \"300388277\" \"English\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300388277\", \"type\": \"Language\", \"_label\": \"English\"}")
    , ("a Getty number is a string",               stdFailsWith "expectedRefinement = \"Line\""
                                                                "let g : Document =\n  base/aat 300033618 \"Painting\"\n")

      -- Types classified by their meta-type
    , ("work-type is classified as Type of Work",  stdToJSON "let g : Document =\n  base/work_type \"300033618\" \"Painting\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300033618\", \"type\": \"Type\", \"_label\": \"Painting\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300435443\", \"type\": \"Type\", \"_label\": \"Type of Work\"}]}")
    , ("each type has its meta-type",              stdToJSON (classified <> doc' [ "style = labels_of (kinds (base/style \"1\" \"x\"))", "shape = labels_of (kinds (base/shape \"1\" \"x\"))"
                                                                        , "nationality = labels_of (kinds (base/nationality \"1\" \"x\"))", "occupation = labels_of (kinds (base/occupation \"1\" \"x\"))"
                                                                        , "statement-kind = labels_of (kinds (base/statement_kind \"1\" \"x\"))" ])
                                                             "{\"style\": [\"Style\"], \"shape\": [\"Shape\"], \"nationality\": [\"Nationality\"], \"occupation\": [\"Occupation\"], \"statement-kind\": [\"Brief Text\"]}")
    , ("it is the type written out",               stdToJSON "import std/record\nlet g : Document =\n  r = base/nationality \"300111188\" \"French\" == record/adjoin (base/aat \"300111188\" \"French\") (classified_as = vocab/nationality)\n"
                                                             "{\"r\": true}")
    , ("its meta-type is not added twice",         stdToJSON "import std/record\nlet g : Document =\n  record/adjoin (base/work_type \"300033618\" \"Painting\") (classified_as = vocab/type_of_work)\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300033618\", \"type\": \"Type\", \"_label\": \"Painting\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300435443\", \"type\": \"Type\", \"_label\": \"Type of Work\"}]}")

      -- Embedded nodes
    , ("name takes its kind first",                stdToJSON "let g : Document =\n  base/name vocab/primary_name \"Spring\"\n"
                                                             "{\"type\": \"Name\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300404670\", \"type\": \"Type\", \"_label\": \"Primary Name\"}], \"content\": \"Spring\"}")
    , ("a name's kind is a record",                stdFailsWith "expectedRefinement = \"Record\""
                                                                "let g : Document =\n  base/name \"Primary\" \"Spring\"\n")
    , ("identifier builds an Identifier",          stdToJSON "let g : Document =\n  base/identifier (base/aat \"300312355\" \"Accession Number\") \"2014.62\"\n"
                                                             "{\"type\": \"Identifier\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300312355\", \"type\": \"Type\", \"_label\": \"Accession Number\"}], \"content\": \"2014.62\"}")
    , ("statement classifies its kind Brief Text", stdToJSON "let g : Document =\n  base/statement (base/aat \"300435429\" \"Material Statement\") \"Oil on canvas\"\n"
                                                             "{\"type\": \"LinguisticObject\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300435429\", \"type\": \"Type\", \"_label\": \"Material Statement\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300418049\", \"type\": \"Type\", \"_label\": \"Brief Text\"}]}], \"content\": \"Oil on canvas\"}")
    , ("a statement-kind is Brief Text once",      stdToJSON "let g : Document =\n  r = base/statement (base/statement_kind \"300435429\" \"Material Statement\") \"Oil\" == base/statement (base/aat \"300435429\" \"Material Statement\") \"Oil\"\n"
                                                             "{\"r\": true}")
    , ("description is Linked Art's Description",  stdToJSON "let g : Document =\n  base/description \"Amsterdam is a city in the Netherlands\"\n"
                                                             "{\"type\": \"LinguisticObject\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300435416\", \"type\": \"Type\", \"_label\": \"Description\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300418049\", \"type\": \"Type\", \"_label\": \"Brief Text\"}]}], \"content\": \"Amsterdam is a city in the Netherlands\"}")

      -- A record, as a literal or threaded
    , ("a record written as a literal",            stdToJSON (  "let g : Document =\n  id            = \"https://linked.art/example/person/manet\" :: Uri\n  type          = \"Person\"\n  _label        = \"Manet\"\n"
                                                             <> "  identified_by = [ base/name vocab/primary_name \"Manet\" ]\n"
                                                             <> "  classified_as = [ base/nationality \"300111188\" \"French\" | base/occupation \"300025136\" \"Painter\" ]\n" )
                                                             (  "{\"id\": \"https://linked.art/example/person/manet\", \"type\": \"Person\", \"_label\": \"Manet\","
                                                             <> " \"identified_by\": [{\"type\": \"Name\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300404670\", \"type\": \"Type\", \"_label\": \"Primary Name\"}], \"content\": \"Manet\"}],"
                                                             <> " \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300111188\", \"type\": \"Type\", \"_label\": \"French\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300379842\", \"type\": \"Type\", \"_label\": \"Nationality\"}]},"
                                                             <> " {\"id\": \"http://vocab.getty.edu/aat/300025136\", \"type\": \"Type\", \"_label\": \"Painter\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300263369\", \"type\": \"Type\", \"_label\": \"Occupation\"}]}]}" ))
    , ("is the record threaded, with then adjoin", stdToJSON (  "import std/record\nlet g : Document =\n  r = written == threaded\n"
                                                             <> "  where written  = (id = manet; type = \"Person\"; _label = \"Manet\"; identified_by = [ base/name vocab/primary_name \"Manet\" ]"
                                                             <> "; classified_as = [ base/nationality \"300111188\" \"French\" | base/occupation \"300025136\" \"Painter\" ])\n"
                                                             <> "        threaded = (id = manet; type = \"Person\"; _label = \"Manet\")"
                                                             <> " with identified_by = [ base/name vocab/primary_name \"Manet\" ]"
                                                             <> " with classified_as = [ base/nationality \"300111188\" \"French\" ]"
                                                             <> " |> record/adjoin (classified_as = base/occupation \"300025136\" \"Painter\")\n"
                                                             <> "        manet    = \"https://linked.art/example/person/manet\" :: Uri\n" )
                                                             "{\"r\": true}")

      -- What linked-art/base offers
    , ("with writes a set as it is given",         stdToJSON "let g : Document =\n  include (type = \"Person\")\n  classified_as = base/nationality \"300111188\" \"French\"\n"
                                                             "{\"type\": \"Person\", \"classified_as\": {\"id\": \"http://vocab.getty.edu/aat/300111188\", \"type\": \"Type\", \"_label\": \"French\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300379842\", \"type\": \"Type\", \"_label\": \"Nationality\"}]}}")
    , ("linked-art/base exports its constructors only",   stdFailsWith "exports: aat, core, description, identifier, language, name, nationality, occupation, shape, statement, statement_kind, style, tgn, ulan, work_type."
                                                                "let g : Document =\n  base/nope 1\n")
    , ("core builds an id, a type and a _label",   stdToJSON "let g : Document =\n  base/core (\"https://a.org/1\" :: Uri) \"HumanMadeObject\" \"A\"\n"
                                                             "{\"id\": \"https://a.org/1\", \"type\": \"HumanMadeObject\", \"_label\": \"A\"}")
    , ("core's id is a URI",                       stdFailsWith "expectedRefinement = \"Uri\""
                                                                "let g : Document =\n  base/core \"not a uri\" \"HumanMadeObject\" \"A\"\n")
    , ("meta-typed is private",                    stdFailsWith "unexportedName = \"meta_typed\""
                                                                "let g : Document =\n  base/meta_typed vocab/style \"1\" \"x\"\n")
    ]


-- linked-art/time: Linked Art's time spans. A span's end is included, so each ends at its last second,
-- leap years included; each takes a date written to its precision.
time :: Group
time = Group "linked-art/time: Linked Art's time spans"
    [ ("span builds a TimeSpan",                   timeToJSON "time/span \"1881-01-01T00:00:00Z\" \"1881-06-30T23:59:59Z\""
                                                              "1881-01-01T00:00:00Z" "1881-06-30T23:59:59Z")
    , ("a span's ends are dates",                  timeFailsWith "expectedRefinement = \"Date\""
                                                                 "time/span \"soon\" \"later\"")
    , ("between is begun in one span, ended in another", timeToJSON4 "time/between (time/day \"1848-08-01\") (time/span \"1848-09-09T00:00:00Z\" \"1848-09-30T23:59:59Z\")"
                                                                  "1848-08-01T00:00:00Z" "1848-08-01T23:59:59Z" "1848-09-09T00:00:00Z" "1848-09-30T23:59:59Z")
    , ("its spans are records with their bounds",  timeFailsWith "expectedRefinement = \"Record begin_of_the_begin \\8614 (?earliest : Date); end_of_the_end \\8614 (?latest_start : Date) ..\""
                                                                 "time/between \"1848-08-01\" (time/year \"1848\")")
    , ("day is a day, to its last second",         timeToJSON "time/day \"1832-01-23\""
                                                              "1832-01-23T00:00:00Z" "1832-01-23T23:59:59Z")
    , ("day-range includes both days",           timeToJSON "time/day_range \"1848-08-01\" \"1848-08-20\""
                                                              "1848-08-01T00:00:00Z" "1848-08-20T23:59:59Z")
    , ("month ends on its last day",               timeToJSON "time/month \"1881-02\""
                                                              "1881-02-01T00:00:00Z" "1881-02-28T23:59:59Z")
    , ("in a leap year too",                       timeToJSON "time/month \"1880-02\""
                                                              "1880-02-01T00:00:00Z" "1880-02-29T23:59:59Z")
    , ("year ends on the 31st of December",        timeToJSON "time/year \"1881\""
                                                              "1881-01-01T00:00:00Z" "1881-12-31T23:59:59Z")
    , ("year-range includes both years",           timeToJSON "time/year_range \"1880\" \"1885\""
                                                              "1880-01-01T00:00:00Z" "1885-12-31T23:59:59Z")
    , ("in an event",                              compilesToJSON "import linked_art/time\nlet g : Document =\n  born =\n    type     = \"Birth\"\n    timespan = time/day \"1832-01-23\"\n"
                                                                  "{\"born\": {\"type\": \"Birth\", \"timespan\": {\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"1832-01-23T00:00:00Z\", \"end_of_the_end\": \"1832-01-23T23:59:59Z\"}}}")
    , ("linked-art/time compiles without warnings",       compilesWithoutWarnings "import linked_art/time\nlet g : Document =\n  time/year \"1881\"\n")
    , ("linked-art/time exports its spans only",          timeFailsWith "exports: between, day, day_range, month, span, year, year_range."
                                                                 "time/nope")
    , ("a date is written as a string",            timeFailsWith "expectedRefinement = \"Line\""
                                                                 "time/year 1881")

      -- Pinned limit: a text that is not a date is reported inside linked-art/time, where it
      -- becomes one, not at the call
    , ("a bad date is reported in linked-art/time",       importsFailIn "lib/linked_art/time.ouro" ["expectedRefinement = \"Date\""] []
                                                                 "import linked_art/time\nlet g : Document =\n  r = time/day \"1832-13-40\"\n")
    ]
    where
    timeToJSON src begin end = compilesToJSON (withTime src)
                                              ("{\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"" <> begin <> "\", \"end_of_the_end\": \"" <> end <> "\"}")
    timeFailsWith message src = failsWith message (withTime src)
    timeToJSON4 src bb eb be ee = compilesToJSON (withTime src)
                                                 (  "{\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"" <> bb <> "\", \"end_of_the_begin\": \"" <> eb
                                                 <> "\", \"begin_of_the_end\": \"" <> be <> "\", \"end_of_the_end\": \"" <> ee <> "\"}" )
    -- A document of the given expression, linked_art/time imported
    withTime src = "import linked_art/time\nlet g : Document =\n  " <> src <> "\n"


-- linked-art/vocab: the 18 terms Linked Art requires, each a Getty AAT Type
vocab :: Group
vocab = Group "linked-art/vocab: the terms Linked Art requires"
    [ ("every required term, by its AAT number",   stdToJSON (  "let g : Document =\n  ids = image [ vocab/primary_name | vocab/display_name | vocab/sort_name | vocab/sort_value"
                                                             <> " | vocab/brief_text | vocab/type_of_work | vocab/style | vocab/shape | vocab/nationality | vocab/occupation | vocab/color"
                                                             <> " | vocab/exhibition_activity | vocab/provenance_activity | vocab/professional_activity | vocab/publication_activity"
                                                             <> " | vocab/promise_activity | vocab/collection_item | vocab/artwork ] id\n" )
                                                             (  "{\"ids\": [\"http://vocab.getty.edu/aat/300404670\", \"http://vocab.getty.edu/aat/300404669\", \"http://vocab.getty.edu/aat/300451544\", \"http://vocab.getty.edu/aat/300456575\","
                                                             <> " \"http://vocab.getty.edu/aat/300418049\", \"http://vocab.getty.edu/aat/300435443\", \"http://vocab.getty.edu/aat/300015646\", \"http://vocab.getty.edu/aat/300056273\","
                                                             <> " \"http://vocab.getty.edu/aat/300379842\", \"http://vocab.getty.edu/aat/300263369\", \"http://vocab.getty.edu/aat/300080438\", \"http://vocab.getty.edu/aat/300054766\","
                                                             <> " \"http://vocab.getty.edu/aat/300055863\", \"http://vocab.getty.edu/aat/300393177\", \"http://vocab.getty.edu/aat/300054686\", \"http://vocab.getty.edu/aat/300435599\","
                                                             <> " \"http://vocab.getty.edu/aat/300404024\", \"http://vocab.getty.edu/aat/300133025\"]}" ))
    , ("a term is a Type with its label",          stdToJSON "let g : Document =\n  vocab/primary_name\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300404670\", \"type\": \"Type\", \"_label\": \"Primary Name\"}")
    , ("linked-art/vocab exports the 18 terms only",      stdFailsWith "exports: artwork, brief_text, collection_item, color, display_name, exhibition_activity, nationality, occupation, primary_name, professional_activity, promise_activity, provenance_activity, publication_activity, shape, sort_name, sort_value, style, type_of_work."
                                                                "let g : Document =\n  vocab/nope\n")
    , ("its helper is private",                    stdFailsWith "unexportedName = \"term\""
                                                                "let g : Document =\n  vocab/term \"1\" \"x\"\n")
    ]


-- linked-art/object: dimensions, units, materials, and the statements and part types that describe them
object :: Group
object = Group "linked-art/object: physical characteristics"
    [ ("height is a Dimension classified Height",  stdToJSON "let g : Document =\n  object/height 379.5 object/centimeters\n"
                                                             "{\"type\": \"Dimension\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300055644\", \"type\": \"Type\", \"_label\": \"Height\"}], \"value\": 379.5, \"unit\": {\"id\": \"http://vocab.getty.edu/aat/300379098\", \"type\": \"MeasurementUnit\", \"_label\": \"centimeters\"}}")
    , ("each kind has its AAT number",             stdToJSON (classified <> doc' [ "ids = ids_of (kinds_of [ object/height 1 object/meters | object/width 1 object/meters | object/depth 1 object/meters | object/weight 1 object/grams ])" ])
                                                             "{\"ids\": [\"http://vocab.getty.edu/aat/300055644\", \"http://vocab.getty.edu/aat/300055647\", \"http://vocab.getty.edu/aat/300072633\", \"http://vocab.getty.edu/aat/300056240\"]}")
    , ("each unit is Linked Art's",                stdToJSON (  "let g : Document =\n  ids = image [ object/centimeters | object/millimeters | object/meters | object/inches | object/feet"
                                                             <> " | object/grams | object/kilograms | object/pounds ] id\n" )
                                                             (  "{\"ids\": [\"http://vocab.getty.edu/aat/300379098\", \"http://vocab.getty.edu/aat/300379097\", \"http://vocab.getty.edu/aat/300379099\", \"http://vocab.getty.edu/aat/300379100\","
                                                             <> " \"http://vocab.getty.edu/aat/300379101\", \"http://vocab.getty.edu/aat/300379225\", \"http://vocab.getty.edu/aat/300379226\", \"http://vocab.getty.edu/aat/300379254\"]}" ))
    , ("dimension takes any kind",                 stdToJSON (classified <> doc' [ "k = labels_of (kinds (object/dimension (base/aat \"300055642\" \"Unknown Physical Dimension\") 12 object/centimeters))" ])
                                                             "{\"k\": [\"Unknown Physical Dimension\"]}")
    , ("a value is a number",                      stdFailsWith "expectedRefinement = \"Number\""
                                                                "let g : Document =\n  object/height \"379.5\" object/centimeters\n")
    , ("material is typed Material",               stdToJSON "let g : Document =\n  object/material \"300014078\" \"canvas\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300014078\", \"type\": \"Material\", \"_label\": \"canvas\"}")
    , ("the statements are Brief Text",            stdToJSON (classified <> doc' [ "kinds = ids_of (kinds_of [ object/dimension_statement \"379.5 cm\" | object/material_statement \"Oil on canvas\" ])"
                                                                        , "meta = labels_of (kinds_of (kinds (object/material_statement \"Oil on canvas\")))" ])
                                                             "{\"kinds\": [\"http://vocab.getty.edu/aat/300435430\", \"http://vocab.getty.edu/aat/300435429\"], \"meta\": [\"Brief Text\"]}")
    , ("the statements are labelled as Linked Art", stdToJSON (classified <> "let g : Document =\n  labels_of (kinds_of [ object/dimension_statement \"379.5 cm\" | object/material_statement \"Oil on canvas\" ])\n")
                                                             "[\"Dimensions Statement\", \"Materials Statement\"]")
    , ("part-type is classified Part Type",        stdToJSON "let g : Document =\n  object/part_type \"300014844\" \"Support\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300014844\", \"type\": \"Type\", \"_label\": \"Support\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300241583\", \"type\": \"Type\", \"_label\": \"Part Type\"}]}")
    , ("linked-art/object exports these only",            stdFailsWith "exports: centimeters, day_unit, depth, dimension, dimension_statement, feet, grams, height, inches, kilobytes, kilograms, material, material_statement, meters, millimeters, part_type, pixels, pounds, unit, weight, width."
                                                                "let g : Document =\n  object/nope\n")
    ]


-- linked-art/actor: name parts, gender, a professional life, and contact points
actor :: Group
actor = Group "linked-art/actor: people and groups"
    [ ("a Name with its parts",                    stdToJSON "let g : Document =\n  include base/name vocab/primary_name \"Rembrandt van Rijn\"\n  part = [ actor/given_name \"Rembrandt\" | actor/family_name \"van Rijn\" ]\n"
                                                             (  "{\"type\": \"Name\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300404670\", \"type\": \"Type\", \"_label\": \"Primary Name\"}], \"content\": \"Rembrandt van Rijn\","
                                                             <> " \"part\": [{\"type\": \"Name\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300404651\", \"type\": \"Type\", \"_label\": \"Given Name\"}], \"content\": \"Rembrandt\"},"
                                                             <> " {\"type\": \"Name\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300404652\", \"type\": \"Type\", \"_label\": \"Family Name\"}], \"content\": \"van Rijn\"}]}" ))
    , ("a middle name",                            stdToJSON (classified <> doc' [ "k = ids_of (kinds (actor/middle_name \"Harmenszoon\"))" ])
                                                             "{\"k\": [\"http://vocab.getty.edu/aat/300404654\"]}")
    , ("gender is classified Gender",              stdToJSON "let g : Document =\n  actor/gender \"300189559\" \"Male\"\n"
                                                             "{\"id\": \"http://vocab.getty.edu/aat/300189559\", \"type\": \"Type\", \"_label\": \"Male\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300055147\", \"type\": \"Type\", \"_label\": \"Gender\"}]}")
    , ("active is a professional Activity",        stdToJSON "let g : Document =\n  actor/active (time/year_range \"1625\" \"1669\")\n"
                                                             "{\"type\": \"Activity\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300393177\", \"type\": \"Type\", \"_label\": \"Professional Activity\"}], \"timespan\": {\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"1625-01-01T00:00:00Z\", \"end_of_the_end\": \"1669-12-31T23:59:59Z\"}}")
    , ("contact points are Identifiers",           stdToJSON (classified <> doc' [ "k = ids_of (kinds_of [ actor/street_address \"a\" | actor/telephone \"b\" | actor/email \"c\" ])"
                                                                        , "t = (actor/email \"c\") | Record type ↦ ?t .. = [ t ]", "                      | otherwise = [ ]" ])
                                                             "{\"k\": [\"http://vocab.getty.edu/aat/300386983\", \"http://vocab.getty.edu/aat/300435688\", \"http://vocab.getty.edu/aat/300435686\"], \"t\": [\"Identifier\"]}")
    , ("linked-art/actor exports these only",             stdFailsWith "exports: active, email, family_name, gender, given_name, middle_name, street_address, telephone."
                                                                "let g : Document =\n  actor/nope\n")
    ]


-- linked-art/provenance: a purchase, its parts, money and currencies
provenance :: Group
provenance = Group "linked-art/provenance: changes of ownership"
    [ ("a purchase: title one way, money the other", stdToJSON (  "let g : Document =\n  provenance/purchase (id = \"https://a.org/spring\" :: Uri; type = \"HumanMadeObject\") (id = \"https://a.org/manet\" :: Uri; type = \"Person\")"
                                                               <> " (id = \"https://a.org/proust\" :: Uri; type = \"Person\") (provenance/money 3000 (provenance/currency \"300412016\" \"French Francs\")) (time/year \"1881\")\n" )
                                                               (  "{\"type\": \"Activity\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300055863\", \"type\": \"Type\", \"_label\": \"Provenance Activity\"}],"
                                                               <> " \"timespan\": {\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"1881-01-01T00:00:00Z\", \"end_of_the_end\": \"1881-12-31T23:59:59Z\"},"
                                                               <> " \"part\": [{\"type\": \"Acquisition\", \"transferred_title_of\": [{\"id\": \"https://a.org/spring\", \"type\": \"HumanMadeObject\"}],"
                                                               <> " \"transferred_title_from\": [{\"id\": \"https://a.org/manet\", \"type\": \"Person\"}], \"transferred_title_to\": [{\"id\": \"https://a.org/proust\", \"type\": \"Person\"}]},"
                                                               <> " {\"type\": \"Payment\", \"paid_amount\": {\"type\": \"MonetaryAmount\", \"value\": 3000, \"currency\": {\"id\": \"http://vocab.getty.edu/aat/300412016\", \"type\": \"Currency\", \"_label\": \"French Francs\"}},"
                                                               <> " \"paid_from\": [{\"id\": \"https://a.org/proust\", \"type\": \"Person\"}], \"paid_to\": [{\"id\": \"https://a.org/manet\", \"type\": \"Person\"}]}]}" ))
    , ("a record writes its id beside it",         stdToJSON (  "let g : Document =\n  id     = \"https://a.org/p/1\" :: Uri\n  _label = \"Purchase\"\n  include provenance/purchase (type = \"HumanMadeObject\") (type = \"Person\") (type = \"Group\")"
                                                             <> " (provenance/money 1 provenance/euros) (time/year \"1881\")\n" )
                                                             (  "{\"id\": \"https://a.org/p/1\", \"_label\": \"Purchase\", \"type\": \"Activity\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300055863\", \"type\": \"Type\", \"_label\": \"Provenance Activity\"}],"
                                                             <> " \"timespan\": {\"type\": \"TimeSpan\", \"begin_of_the_begin\": \"1881-01-01T00:00:00Z\", \"end_of_the_end\": \"1881-12-31T23:59:59Z\"},"
                                                             <> " \"part\": [{\"type\": \"Acquisition\", \"transferred_title_of\": [{\"type\": \"HumanMadeObject\"}], \"transferred_title_from\": [{\"type\": \"Person\"}], \"transferred_title_to\": [{\"type\": \"Group\"}]},"
                                                             <> " {\"type\": \"Payment\", \"paid_amount\": {\"type\": \"MonetaryAmount\", \"value\": 1, \"currency\": {\"id\": \"http://vocab.getty.edu/aat/300411996\", \"type\": \"Currency\", \"_label\": \"Euros\"}},"
                                                             <> " \"paid_from\": [{\"type\": \"Group\"}], \"paid_to\": [{\"type\": \"Person\"}]}]}" ))
    , ("each currency is Linked Art's",            stdToJSON (  "let g : Document =\n  ids = image [ provenance/british_pounds | provenance/canadian_dollars | provenance/euros | provenance/japanese_yen"
                                                             <> " | provenance/swiss_francs | provenance/us_dollars ] id\n" )
                                                             (  "{\"ids\": [\"http://vocab.getty.edu/aat/300411998\", \"http://vocab.getty.edu/aat/300412000\", \"http://vocab.getty.edu/aat/300411996\","
                                                             <> " \"http://vocab.getty.edu/aat/300411997\", \"http://vocab.getty.edu/aat/300412001\", \"http://vocab.getty.edu/aat/300411994\"]}" ))
    , ("an amount is a number",                    stdFailsWith "expectedRefinement = \"Number\""
                                                                "let g : Document =\n  provenance/money \"3000\" provenance/euros\n")
    , ("linked-art/provenance exports these only",        stdFailsWith "exports: acquisition, british_pounds, canadian_dollars, currency, euros, japanese_yen, money, payment, purchase, swiss_francs, us_dollars."
                                                                "let g : Document =\n  provenance/nope\n")
    ]


-- linked-art/exhibition: the exhibiting, its concept and its set
exhibition :: Group
exhibition = Group "linked-art/exhibition: exhibitions"
    [ ("exhibiting is an exhibition Activity",     stdToJSON "let g : Document =\n  exhibition/exhibiting (\"https://a.org/exh/1\" :: Uri) \"Manet and Modern Beauty\"\n"
                                                             "{\"id\": \"https://a.org/exh/1\", \"type\": \"Activity\", \"_label\": \"Manet and Modern Beauty\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300054766\", \"type\": \"Type\", \"_label\": \"Exhibition Activity\"}]}")
    , ("concept is a PropositionalObject",         stdToJSON "let g : Document =\n  exhibition/concept (\"https://a.org/idea/1\" :: Uri) \"Idea\"\n"
                                                             "{\"id\": \"https://a.org/idea/1\", \"type\": \"PropositionalObject\", \"_label\": \"Idea\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300417531\", \"type\": \"Type\", \"_label\": \"Exhibition\"}]}")
    , ("set is an Exhibition Collection",          stdToJSON "let g : Document =\n  exhibition/set (\"https://a.org/set/1\" :: Uri) \"Objects\"\n"
                                                             "{\"id\": \"https://a.org/set/1\", \"type\": \"Set\", \"_label\": \"Objects\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300378926\", \"type\": \"Type\", \"_label\": \"Exhibition Collection\"}]}")
    , ("an id is a URI",                           stdFailsWith "expectedRefinement = \"Uri\""
                                                                "let g : Document =\n  exhibition/set \"not a uri\" \"Objects\"\n")
    , ("linked-art/exhibition exports these only",        stdFailsWith "exports: concept, exhibiting, set."
                                                                "let g : Document =\n  exhibition/nope\n")
    ]


-- linked-art/digital: an image and a web page, each a DigitalObject at its URL
digital :: Group
digital = Group "linked-art/digital: digital content"
    [ ("picture is shown by a Digital Image",      stdToJSON "let g : Document =\n  digital/picture \"https://a.org/s.jpg\" \"image/jpeg\"\n"
                                                             (  "{\"type\": \"VisualItem\", \"digitally_shown_by\": [{\"type\": \"DigitalObject\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300215302\", \"type\": \"Type\", \"_label\": \"Digital Image\"}],"
                                                             <> " \"format\": \"image/jpeg\", \"access_point\": [{\"id\": \"https://a.org/s.jpg\", \"type\": \"DigitalObject\"}]}]}" ))
    , ("web-page is carried by a Web Page",        stdToJSON "let g : Document =\n  digital/web_page \"https://a.org/s\"\n"
                                                             (  "{\"type\": \"LinguisticObject\", \"digitally_carried_by\": [{\"type\": \"DigitalObject\", \"classified_as\": [{\"id\": \"http://vocab.getty.edu/aat/300264578\", \"type\": \"Type\", \"_label\": \"Web Page\"}],"
                                                             <> " \"format\": \"text/html\", \"access_point\": [{\"id\": \"https://a.org/s\", \"type\": \"DigitalObject\"}]}]}" ))
    , ("a URL is a URI",                           stdFailsWith "expectedRefinement = \"Uri\""
                                                                "let g : Document =\n  digital/web_page \"a.org\"\n")
    , ("linked-art/digital exports these only",           stdFailsWith "exports: picture, web_page."
                                                                "let g : Document =\n  digital/nope\n")
    ]


-- linked-art: a document, Linked Art's context put first, its root an entity with an id and a type
document :: Group
document = Group "linked-art: a document, its context first"
    [ ("document puts the context first",          compilesToJSON "import linked_art\nlet g : Document =\n  linked_art/document (id = \"https://linked.art/example/a\"; type = \"Person\")\n"
                                                                  "{\"@context\": \"https://linked.art/ns/v1/linked-art.json\", \"id\": \"https://linked.art/example/a\", \"type\": \"Person\"}")
    , ("the context is a value of its own",        compilesToJSON "import linked_art\nlet g : Document =\n  c = linked_art/context\n"
                                                                  "{\"c\": \"https://linked.art/ns/v1/linked-art.json\"}")
    , ("a root without an id is refused",          failsWith "Missing \"id\""
                                                             "import linked_art\nlet g : Document =\n  linked_art/document (type = \"Person\")\n")
    , ("as is one whose id is no URI",             failsWith "expectedRefinement = \"Root\""
                                                             "import linked_art\nlet g : Document =\n  linked_art/document (id = 1; type = \"Person\")\n")
    ]


-- All of std together
everyModule :: Group
everyModule = Group "linked-art: every module"
    [ ("linked-art compiles without warnings",     compilesWithoutWarnings (withStd "let g : Document =\n  r = 1\n"))
    ]
