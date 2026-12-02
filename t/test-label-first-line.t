# Test that a script whose first line of code starts with a label is
# formatted at level 0 when -ci >= -i (git #229): the guess of the starting
# indentation level added -ci for an outdented label, but a label in the
# first column was not outdented.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOM';
SWITCH: {
last SWITCH if $x;
}
LINE: while ( my $l = <STDIN> ) {
print $l;
}
sub foo {
return 1;
}
EOM

my $expect = <<'EOM';
SWITCH: {
    last SWITCH if $x;
}
LINE: while ( my $l = <STDIN> ) {
    print $l;
}

sub foo {
    return 1;
}
EOM

my @argvs = ( '-i=4 -ci=4', '-i=4 -ci=6', '-i=4 -ci=2' );
plan tests => scalar(@argvs);

foreach my $argv (@argvs) {
    my $output;
    Perl::Tidy::perltidy(
        argv        => "-npro -nmem $argv",
        source      => \$source,
        destination => \$output,
    );
    is( $output, $expect, "first line label with $argv" );
}
