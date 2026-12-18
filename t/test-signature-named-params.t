# Test named parameters in sub signatures (perl 5.44), as in
#    sub f ( $x, :$alpha, :$beta = 1 ) { ... }
#    f( 1, alpha => 2 );
# perltidy must not add a space after the ':', --warn-mismatched-args
# must count two args, a name and a value, for each named parameter, and
# --warn-variable-types must check named parameters like the others.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 3;

sub run_perltidy {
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
    return ( $output, $errorfile_string );
}

my $source = <<'EOS';
sub f ($x, :$alpha, :$beta = 1) { return $x }
EOS

my $expect = <<'EOS';
sub f ( $x, :$alpha, :$beta = 1 ) { return $x }
EOS

my ($output) = run_perltidy($source);
is( $output, $expect, 'no space after the colon of a named parameter' );

$source = <<'EOS';
sub f ( $x, :$alpha, :$beta = 1 ) { return $x }
my $r = f( 1, alpha => 2 );
$r = f( 1, alpha => 2, beta => 3 );
$r = f( 1, 2, 3, 4, 5, 6 );
EOS

$expect = <<'EOS';
1:o:f:3-5:3:6: excess args passed at 1 of 3 calls (line 4)
EOS

sub get_report {
    my ( $src,       @args )   = @_;
    my ( $output_uu, $errors ) = run_perltidy( $src, @args );

    # Keep the lines of the reports
    if ( !defined($errors) ) { $errors = q{} }
    my @lines = grep { /^\d+:/ } split /\n/, $errors;
    return join( q{}, map { "$_\n" } @lines );
}

my $report = get_report( $source, '-wma' );
is( $report, $expect, '-wma: two args for each named parameter' );

$source = <<'EOS';
sub g ( $x, :$alpha, :$beta = 1 ) { return $x + $beta }
sub h (:$k) { my $k = 1; return $k }
EOS

$expect = <<'EOS';
1:u: sub signature $alpha
2:u: sub signature $k
2:r: my $k: reused - see line 2
EOS

$report = get_report( $source, '-wvt=*' );
is( $report, $expect, '-wvt: named parameters are checked' );
