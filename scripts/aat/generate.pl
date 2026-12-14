# Generates the bundled aat/ modules, lib/aat/*.ouro, in ML Ouro, from Linked Art's recommended
# terms, the table extract.pl writes, and from the terms Linked Art's examples use beyond them,
# the table examples.tsv, written by hand in the same form: one module per section, one constant
# per term, built with the linked_art constructor of the pattern Linked Art gives that kind of term.
#
#   perl scripts/aat/generate.pl scripts/aat/recommended.tsv scripts/aat/examples.tsv lib/aat
#
# The modules are generated, never edited: change a table or this script, and run it again.
use strict;
use warnings;
use Text::Wrap qw(wrap $columns);

my ($table, $examples, $out) = @ARGV;
die "usage: generate.pl recommended.tsv examples.tsv lib/aat\n" unless $table && $examples && $out;

# Each section of the table: its module, the linked-art module and constructor that build its terms,
# what its terms are, and, for a term that is an instance rather than a Type, what the
# documentation says it is. A Type's label is its name in the table, and its documentation the
# table's description; an instance's label is the table's description as the table writes it,
# lower-case for a material or a unit, and its documentation that description, capitalised.
my %sections = (
    "Name Types"        => ["name-type",       "linked-art/base",       "base/aat",            "each a Type, to classify a Name"],
    "Identifier Types"  => ["identifier-type", "linked-art/base",       "base/aat",            "each a Type, to classify an Identifier"],
    "Statement Types"   => ["statement-type",  "linked-art/base",       "base/statement-kind", "each a kind of statement, classified as Brief Text, as Linked Art requires"],
    "Object Types"      => ["object-type",     "linked-art/base",       "base/work-type",      "each a type of work, classified as Type of Work, as Linked Art requires"],
    "Place Types"       => ["place-type",      "linked-art/base",       "base/aat",            "each a Type, to classify a Place"],
    "Group Types"       => ["group-type",      "linked-art/base",       "base/aat",            "each a Type, to classify a Group"],
    "Digital Types"     => ["digital-type",    "linked-art/base",       "base/aat",            "each a Type, to classify a DigitalObject"],
    "Set Types"         => ["set-type",        "linked-art/base",       "base/aat",            "each a Type, to classify a Set"],
    "Dimension Types"   => ["dimension-type",  "linked-art/base",       "base/aat",            "each a Type, to classify a Dimension"],
    "Languages"         => ["language",        "linked-art/base",       "base/language",       "each a Language",                             "a language"],
    "Measurement Units" => ["unit",            "linked-art/object",     "object/unit",         "each a MeasurementUnit, for a Dimension",     "a unit of measurement"],
    "Materials"         => ["material",        "linked-art/object",     "object/material",     "each a Material, for made_of",                "a material"],
    "Currencies"        => ["currency",        "linked-art/provenance", "provenance/currency", "each a Currency, for a MonetaryAmount",       "a currency"],
    "Nationalities"     => ["nationality",     "linked-art/base",       "base/nationality",    "each classified as Nationality, as Linked Art requires", "a nationality"],
    "Occupations"       => ["occupation",      "linked-art/base",       "base/occupation",     "each classified as Occupation, as Linked Art requires",  "an occupation"],
    "Shapes"            => ["shape",           "linked-art/base",       "base/shape",          "each classified as Shape, as Linked Art requires",       "a shape"],
    "Activity Types"    => ["activity-type",   "linked-art/base",       "base/aat",            "each a Type, to classify an Activity"],
    "Price Types"       => ["price-type",      "linked-art/base",       "base/aat",            "each a Type, to classify a MonetaryAmount"],
    "Part Types"        => ["part-type",       "linked-art/object",     "object/part-type",    "each classified as Part Type, for a part of an object"],
    "Techniques"        => ["technique",       "linked-art/base",       "base/aat",            "each a Type, for the technique of an Activity"],
    "Right Types"       => ["right-type",      "linked-art/base",       "base/aat",            "each a Type, to classify a Right"],
    "Provenance Types"  => ["provenance-type", "linked-art/base",       "base/aat",            "each a Type, to classify an event of provenance or a part of one"],
    "Genders"           => ["gender",          "linked-art/actor",      "actor/gender",        "each classified as Gender, as Linked Art requires"],
    "Styles"            => ["style",           "linked-art/base",       "base/style",          "each classified as Style, as Linked Art requires"],
    "Visual Types"      => ["visual-type",     "linked-art/base",       "base/aat",            "each a Type, to classify a VisualItem"],
    "Role Types"        => ["role-type",       "linked-art/base",       "base/aat",            "each a Type, to classify a part of an Activity by the role of who carries it out"],
);

# A name as ML Ouro writes it, in snake_case: the tables above keep the kebab-case of the names
# they were first written with, and every name is written through this
sub snake {
    my ($name) = @_;
    $name =~ tr/-/_/;
    return $name;
}

# Names that cannot be a term's own: the time units are built-ins, and map is a special form
my %renamed = (
    "unit/years"   => "year-unit",
    "unit/months"  => "month-unit",
    "unit/days"    => "day-unit",
    "unit/hours"   => "hour-unit",
    "unit/minutes" => "minute-unit",
    "unit/seconds" => "second-unit",
    "object-type/map" => "map-object",
);

# The ISO codes of aat/language/iso and aat/currency/iso, which give every language and every
# currency its code as its notation, as Linked Art's examples mostly write them: a module's
# variant, what its codes are, and each term's code. A language's code is ISO 639-1's two
# letters; Ancient Greek has none, so it has ISO 639-3's grc. A currency's is ISO 4217's.
my %variants = (
    "language" => ["ISO 639", "The codes are ISO 639-1's two letters; Ancient Greek has none, so it has ISO 639-3's grc.", \my %iso],
    "currency" => ["ISO 4217", "The codes are ISO 4217's three letters.", \my %iso4217],
);

%iso4217 = (
    "british-pounds" => "GBP", "canadian-dollar" => "CAD", "euros"      => "EUR",
    "japanese-yen"   => "JPY", "swiss-franc"     => "CHF", "us-dollars" => "USD",
    "french-francs"  => "FRF",
);

%iso = (
    "ancient-greek" => "grc", "arabic"     => "ar", "chinese"    => "zh", "danish"   => "da",
    "dutch"         => "nl",  "english"    => "en", "farsi"      => "fa", "finnish"  => "fi",
    "french"        => "fr",  "german"     => "de", "greek"      => "el", "hebrew"   => "he",
    "hindi"         => "hi",  "icelandic"  => "is", "irish"      => "ga", "italian"  => "it",
    "japanese"      => "ja",  "korean"     => "ko", "latin"      => "la", "norwegian" => "no",
    "polish"        => "pl",  "portuguese" => "pt", "romanian"   => "ro", "russian"  => "ru",
    "spanish"       => "es",  "swedish"    => "sv", "tamil"      => "ta", "thai"     => "th",
    "turkish"       => "tr",  "urdu"       => "ur", "welsh"      => "cy",
);

# A term's function name, from its name in the table: Given Name is given-name, partsUnit is
# parts, and Museum (as Place) is museum, the module saying it is a Place, as Auction House
# (place) is place-type/auction-house
sub function_name {
    my ($module, $name) = @_;
    $name =~ s/\s*\([^)]*\)$//;
    $name =~ s/Unit$//;
    $name = lc $name;
    $name =~ s/[^a-z0-9]+/-/g;
    $name =~ s/^-|-$//g;
    return $renamed{"$module/$name"} // $name;
}

# Capitalises each word, keeping the capitals it has: us dollars is US Dollars as the table
# writes it, and (music) composer is (Music) Composer
sub capitalised {
    my ($text) = @_;
    $text =~ s/(^|[\s(-])([a-z])/$1\u$2/g;
    return $text;
}

sub quoted {
    my ($text) = @_;
    $text =~ s/\\/\\\\/g;
    $text =~ s/"/\\"/g;
    return "\"$text\"";
}

# The tables, by section, in their order: the recommended terms, then those of the examples,
# each section's after the recommended ones, and a section only the examples have last
my (@order, %terms, %examined);
for my $source ([$table, 0], [$examples, 1]) {
    my ($file, $from_examples) = @$source;
    my $section;
    open(my $in, "<", $file) or die "cannot read $file: $!\n";
    while (my $line = <$in>) {
        chomp $line;
        $line =~ s/\r$//;
        next if $line eq "";
        if ($line =~ /^## (.*)$/) {
            $section = $1;
            die "unknown section '$section'\n" unless $sections{$section};
            push @order, $section unless $terms{$section};
            $terms{$section} //= [];
            next;
        }
        my ($name, $number, $description) = split /\t/, $line;
        die "not an AAT number in '$line'\n" unless $number =~ /^300\d{6}$/;
        push @{$terms{$section}}, [$name, $number, $description, $from_examples];
        $examined{$section} = 1 if $from_examples;
    }
    close $in;
}

# The modules generated before are removed first, so a section taken out of the tables takes its
# module with it. Only files this script wrote are removed, known by the comment it heads each
# with, read to its end, since a line break may fall anywhere in it.
mkdir $out unless -d $out;
for my $old (glob("$out/*.ouro"), glob("$out/*/iso.ouro")) {
    open(my $fh, "<", $old) or die "cannot read $old: $!\n";
    my $head = "";
    while (my $line = <$fh>) {
        $head .= $line;
        last if $line =~ /\*\)/;
    }
    close $fh;
    $head =~ s/\s+/ /g;
    next unless $head =~ /^\(\* .*Generated by scripts\/aat\/generate\.pl/;
    unlink $old or die "cannot remove $old: $!\n";
}

for my $section (@order) {
    my ($module, $import, $constructor, $what, $noun) = @{$sections{$section}};
    my (@names, %seen, @defs, $recommended);
    for my $term (@{$terms{$section}}) {
        my ($name, $number, $description, $from_examples) = @$term;
        my $function = function_name($module, $name);
        die "two terms named '$function' in aat/$module\n" if $seen{$function}++;
        my ($label, $doc) = defined $noun
                          ? ($description, capitalised($description) . ", $noun.")
                          : ($name, $description =~ /\.$/ ? $description : "$description.");
        $doc .= " From Linked Art's examples, not its recommended list." if $from_examples;
        $recommended = 1 unless $from_examples;
        push @names, $function;
        push @defs, [$function, $doc, $number, $label];
    }

    my $file = "$out/" . snake($module) . ".ouro";
    open(my $fh, ">", $file) or die "cannot write $file: $!\n";
    binmode $fh;
    my $source = $recommended && $examined{$section}
               ? "the " . lc($section) . " Linked Art recommends, from linked.art/model/vocab/recommended, and those its examples use"
               : $recommended
               ? "the " . lc($section) . " Linked Art recommends, from linked.art/model/vocab/recommended"
               : "the " . lc($section) . " Linked Art's examples use";
    my $tables = $examined{$section}
               ? ($recommended ? "scripts/aat/recommended.tsv and scripts/aat/examples.tsv" : "scripts/aat/examples.tsv")
               : "scripts/aat/recommended.tsv";
    print $fh comment("aat/" . snake($module) . ": $source, $what."
                      . " Generated by scripts/aat/generate.pl from $tables: regenerate it, never edit it.");
    print $fh "import " . snake($import) . "\n\n";
    print $fh exports(@names);
    print $fh join "\n\n", map {
        my ($function, $doc, $number, $label) = @$_;
        definition($function, $doc, snake($constructor) . " \"$number\" " . quoted($label));
    } @defs;
    close $fh;
    print "$file: " . scalar(@names) . " terms\n";

    write_iso($out, $module, lc $section, @defs) if $variants{$module};
}

# aat/language/iso and aat/currency/iso: every term of the module with its ISO code as its notation
sub write_iso {
    my ($out, $module, $plural, @defs) = @_;
    my ($standard, $codes, $table) = @{$variants{$module}};
    mkdir "$out/" . snake($module);
    my $file = "$out/" . snake($module) . "/iso.ouro";
    open(my $fh, ">", $file) or die "cannot write $file: $!\n";
    binmode $fh;
    print $fh comment("aat/" . snake($module) . "/iso: the $plural of aat/" . snake($module) . ", each with its $standard code"
                      . " as its notation, as Linked Art's examples mostly write a $module. $codes"
                      . " Generated by scripts/aat/generate.pl from scripts/aat/recommended.tsv: regenerate it, never edit it.");
    print $fh "import aat/" . snake($module) . "\n\n";
    print $fh exports(map { $_->[0] } @defs);
    print $fh join "\n\n", map {
        my ($function, $doc) = @$_;
        my $code = $table->{$function} // die "no $standard code for the $module '$function'\n";
        $doc =~ s/\.$/, written $code./;
        definition($function, $doc, "include " . snake($module) . "/" . snake($function) . "\n  notation = \"$code\"");
    } @defs;
    close $fh;
    print "$file: " . scalar(@defs) . " terms\n";
}

# A module's opening comment, wrapped, its later lines under its first's text
sub comment {
    my ($text) = @_;
    $columns = 96;
    return wrap("(* ", "   ", $text) . " *)\n";
}

# The export, one name to a line, each under the first, and two blank lines after it
sub exports {
    my (@names) = @_;
    return "export " . join("\n       ", map { snake($_) } @names) . "\n\n\n";
}

# A term: a constant, its documentation, then the call that builds it
sub definition {
    my ($function, $doc, $body) = @_;
    return "let " . snake($function) . " =\n  doc " . documentation($doc) . "\n  $body\n";
}

# A doc as the printer writes one: quoted when it fits in 120 columns, and otherwise a prose,
# its words wrapped to 106 columns, its bars in one column, if the prose gives the text back:
# never one with a line break, two spaces together, or space at either end
sub documentation {
    my ($doc) = @_;
    my $quoted = quoted($doc);
    return $quoted if 8 + length($quoted) <= 120 || $doc =~ /\n|  |^\s|\s$/;
    my (@lines, $line);
    for my $word (split / /, $doc) {
        if (defined $line && length("$line $word") > 106) {
            push @lines, $line;
            undef $line;
        }
        $line = defined $line ? "$line $word" : $word;
    }
    push @lines, $line;
    return "prose | " . join("\n" . (" " x 12) . "| ", @lines);
}
