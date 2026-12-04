# Test that '^' before a '$' is only taken as a case_match pin within the
# parens of 'match' or 'case', and is a binary '^' elsewhere, even where a
# term may be expected, as after 'print $x'.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOM';
print $x ^$y;
printf $x ^$y;
my @l = sort $x ^$y;
case ($v) {
    match( ^$v ) { 1 }
    match( [ ^$a, $b ] ) { 2 }
}
EOM

my $expect = <<'EOM';
print $x ^ $y;
printf $x ^ $y;
my @l = sort $x ^ $y;
case ($v) {
    match ( ^$v )         { 1 }
    match ( [ ^$a, $b ] ) { 2 }
}
EOM

plan tests => 1;

my $output;
Perl::Tidy::perltidy(
    argv        => '-npro -nmem',
    source      => \$source,
    destination => \$output,
);
is( $output, $expect, 'binary ^ and case_match pins' );
