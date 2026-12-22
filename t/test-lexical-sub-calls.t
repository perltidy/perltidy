# Test that --warn-mismatched-args (-wma) and --warn-mismatched-returns
# (-wmr) do not check the calls to lexical subs, declared with 'my' or
# 'state', as documented:
#  - -wmr reported each call of a 'my' sub as a call to a sub without
#    return statements (issues 'x' and 'y');
#  - a call is matched with a sub by its name only, so a call to a lexical
#    sub was checked against a package sub of the same name, or the other
#    way around, depending on which one came last.
# The calls to the other subs are still checked.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 2;

sub get_report {
    my ( $source, @args ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );

    # Keep the lines of the reports
    if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
    my @lines = grep { /^\d+:/ } split /\n/, $errorfile_string;
    return join( q{}, map { "$_\n" } @lines );
}

my $source = <<'EOS';
sub caller1 {
    my sub pair ($n) { return ( $n, $n + 1 ) }
    my ( $a, $b ) = pair(1);
    my $c = pair(2);
    return $a + $b + $c;
}

sub caller2 {
    my sub outer ( $p, $q, $r ) { return $p }
    return outer( 1, 2, 3 );
}
sub outer ($x) { return $x }
my $v = outer(1);

sub caller3 {
    state sub counter ($n) { return $n + 1 }
    return counter(1);
}
sub counter ( $x, $y ) { return $x }
my $w = counter( 1, 2 );

sub plain ($x) { return $x }
my $y = plain( 1, 2 );
my ( $p, $q ) = plain(1);
EOS

my $expect = <<'EOS';
22:o:plain:1:1:2: excess args passed at 1 of 2 calls (line 23)
EOS

is( get_report( $source, '-wma' ), $expect, '-wma: lexical subs skipped' );

$expect = <<'EOS';
22:o:plain:1:1:2: want array with excess count at 1 of 2 calls (line 24)
EOS

is( get_report( $source, '-wmr' ), $expect, '-wmr: lexical subs skipped' );
