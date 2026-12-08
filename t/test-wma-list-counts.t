# Test that --warn-mismatched-args and --warn-mismatched-returns count the
# words of a qw list, do not count a repeated list like '(1) x 2', and
# count the subscript of a list slice, not its list, so that these calls
# are not reported.  The last call really wants too many values.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub two   { my ( $x, $y ) = @_; return $x . $y }
sub words { return qw(a b c) }
sub rep   { my $x = 1; return ($x) x 3 }
sub who   { return (caller)[ 1, 2 ] }
sub last2 { return ( 'a', 'b', 'c' )[ 1, 2 ] }

my $s1 = two( qw(a b) );
my $s2 = two( (1) x 2 );
my $s3 = two( ( 1, 2, 3 )[ 0, 2 ] );
my ( $w1, $w2, $w3 ) = words();
my ( $r1, $r2, $r3 ) = rep();
my ( $f, $l ) = who();
my ( $l1, $l2 ) = last2();
my ( $x1, $x2, $x3, $x4 ) = words();
EOS

my $expect = <<'EOS';
2:o:words:3:3:4: want array with excess count at 1 of 2 calls (line 14)
EOS

plan tests => 1;

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wma', '-wmauc=0', '-wmr' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of the reports
my @lines  = grep { /^\d+:/ } split /\n/, $errorfile_string;
my $report = join( q{}, map { "$_\n" } @lines );
is( $report, $expect, '-wma and -wmr: list counts' );
