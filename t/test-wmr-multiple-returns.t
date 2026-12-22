# Test the message of issue type 'm' (multiple array return sizes) of
# --warn-mismatched-returns (-wmr).  The lines of this issue are those of
# the return statements, but when the sub had several calls, the message
# called them calls, as in "at 2 of 3 calls (lines 3,4)".
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 1;

my $source = <<'EOS';
sub find_libs {
    my ($full) = @_;
    return ( 'java', 'jvm', 'hpi', 'awt' ) if ($full);
    return ( 'java', 'awt' );
}
my ( $libjava, $libjvm, $libhpi, $libawt ) = find_libs(1);
my ( $java, $jvm, $hpi, $awt ) = find_libs(1);
my ( $j, $v, $h, $a ) = find_libs(1);
EOS

my $output;
my $stderr_string;
my $errorfile_string;
Perl::Tidy::perltidy(
    argv        => [ '-npro', '-wmr', '-wmrt=m' ],
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
    errorfile   => \$errorfile_string,
);

# Keep the lines of the report
if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
my @lines = grep { /^\d+:/ } split /\n/, $errorfile_string;

my $expect = <<'EOS';
3:m:find_libs:2-4:4:4: multiple array return sizes at lines 3,4
EOS

is( join( q{}, map { "$_\n" } @lines ), $expect, '-wmr: lines of returns' );
