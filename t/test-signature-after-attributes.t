# Test that a signature which follows sub attributes is found by
# --warn-mismatched-args (-wma) and --warn-variable-types (-wvt), as in
#    sub f :lvalue ( $x, $y ) { ... }
# Since perl 5.28, the attributes come before the signature.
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
sub f :lvalue ( $x, $y ) { return $x }
sub g :prototype($$) :method ( $x, $y = 1 ) { return $x + $y }
my @r = ( f( 1, 2 ), f( 1, 2, 3 ), g( 1, 2, 3 ) );
EOS

my $expect = <<'EOS';
1:o:f:2:2:3: excess args passed at 1 of 2 calls (line 3)
2:o:g:1-2:3:3: excess args passed at line 3
EOS

is( get_report( $source, '-wma' ), $expect, '-wma: signature is counted' );

$expect = <<'EOS';
1:u: sub signature $y
EOS

is( get_report( $source, '-wvt=u' ), $expect, '-wvt: signature is checked' );
