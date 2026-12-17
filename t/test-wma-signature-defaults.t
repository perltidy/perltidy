# Test that --warn-mismatched-args takes a sub signature parameter with a
# '//=' or '||=' default, as in 'sub f ( $x, $y //= 1 )', for an optional
# parameter, like one with an '=' default.  So the calls below which leave
# out these parameters are not reported.  The last call passes too few args.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
use v5.38;
sub eq_default  ( $x, $y = 1 )            { return $x + $y }
sub dor_default ( $x, $y //= 3, $z = 4 )  { return $x + $y + $z }
sub or_default  ( $x, $y ||= 3 )          { return $x + $y }
sub two_args    ( $x, $y, $z //= 3 )      { return $x + $y + $z }
my @r = ( eq_default(1), dor_default(1), or_default(1), dor_default( 1, 2 ) );
my @s = ( or_default( 1, 2 ), two_args( 1, 2 ), two_args(1) );
EOS

my $expect = <<'EOS';
5:u:two_args:2-3:1:2: fewer args than expected passed at 1 of 2 calls (line 7)
EOS

plan tests => 1;

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wma', '-wmauc=0' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of the reports
my @lines  = grep { /^\d+:/ } split /\n/, $errorfile_string;
my $report = join( q{}, map { "$_\n" } @lines );
is( $report, $expect, '-wma: signature parameters with //= or ||=' );
