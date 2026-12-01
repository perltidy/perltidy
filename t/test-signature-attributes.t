# Test that --space-signature-paren and --signature-paren-inner-tightness
# apply to a sub signature which follows attributes, also after a comment,
# and that the space after an attribute without arguments is kept: without
# it, the signature would become the arguments of the attribute.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    [
        '-spit=0', 'sub a8 :lvalue ($q) { $q }',
        'sub a8 : lvalue ( $q ) { $q }'
    ],
    [
        '-spit=2',
        'sub a9 :lvalue :method ( $r ) { $r }',
        'sub a9 : lvalue : method ($r) { $r }'
    ],
    [
        '-ssp=0',
        'sub a5 :prototype($$) ($p) { $p }',
        'sub a5 : prototype($$)($p) { $p }'
    ],
    [ '-ssp=0', 'sub a8 :lvalue ($q) { $q }', 'sub a8 : lvalue ($q) { $q }' ],

    # a comment between the attributes and the signature
    [
        '-spit=2',
        "sub b1 :lvalue # comment\n  ( \$s, \$t ) { \$s }",
        "sub b1 : lvalue    # comment\n  (\$s, \$t) { \$s }"
    ],
);

plan tests => scalar(@cases);

foreach my $case (@cases) {
    my ( $argv, $source, $expect ) = @{$case};
    my $output;
    Perl::Tidy::perltidy(
        argv        => "-npro -nmem $argv",
        source      => \"$source\n",
        destination => \$output,
    );
    is( $output, "$expect\n", "$argv: $source" );
}
