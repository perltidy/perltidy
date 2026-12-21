# Test that --dump-similar-keys (-dsk) and --warn-similar-keys (-wsk) find
# two keys which differ by a missing or extra character next to their last
# character, as in the example 'color, colour' of the manual.  Such keys
# were seen as having two differences, and were not reported with the
# default -skmd=1.  The test uses -wsk, which writes to the error file.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 1;

my $source = <<'EOS';
my %style = ( color => 'red', behavior => 'strict', receive => 1 );
my $c = $style{colour} || $style{color};
my $b = $style{behaviour} || $style{behavior};
my $r = $style{recieve} || $style{receive};
EOS

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wsk' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of pairs, sorted to avoid depending on the hash order
if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
my @pairs = sort grep { /^\w+,\w+,\d+,\d+$/ } split /\n/, $errorfile_string;

my $expect = <<'EOS';
behaviour,behavior,1,2
colour,color,1,2
recieve,receive,1,2
EOS

is( join( q{}, map { "$_\n" } @pairs ), $expect, '-wsk: similar keys found' );
