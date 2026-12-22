# Test that the deletion of a Byte Order Mark (BOM) at the start of the input
# is seen as a change by --assert-tidy (-ast) and --assert-untidy (-asu).
# The BOM is never written to the output, so input which is tidy except for
# its BOM is not output unchanged.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 4;

sub get_errors {
    my ( $source, @args ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    my $err = Perl::Tidy::perltidy(
        argv        => [ '-npro', @args ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    if ( !defined($errorfile_string) ) { $errorfile_string = q{} }
    return ( $err, $errorfile_string );
}

# The source is a byte string, as read from a file
my $source = "\xEF\xBB\xBFmy \$x = 1;\nprint \$x;\n";

my ( $err, $errors ) = get_errors( $source, '-ast' );
is( $err, 2, '-ast: an input with a BOM is not tidy' );
like(
    $errors,
    qr/Byte Order Mark \(BOM\) at the start of the input is not kept/,
    '-ast: the BOM is reported'
);

( $err, $errors ) = get_errors( $source, '-asu' );
is( $err,    0,   '-asu: the assertion holds' );
is( $errors, q{}, '-asu: no assertion failure' );
