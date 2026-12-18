# Test that with -mbl=0, a block comment which a blank line separates from
# a side comment does not become a hanging side comment at the next run.
# The blank line is deleted, so the comment followed the side comment, and
# the next run moved it to the side comment column.  It is now written in
# the first column, as a block comment which directly follows a side
# comment already was with -mbl=0.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 3;

sub tidy {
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
    return $output;
}

my $source = <<'EOS';
sub g {
    my $class = shift;    # Not used

    # Exported subroutines
    my @EXPORT = qw(async);
}
EOS

my $expect = <<'EOS';
sub g {
    my $class = shift;    # Not used
# Exported subroutines
    my @EXPORT = qw(async);
}
EOS

my $output = tidy( $source, '-mbl=0' );
is( $output, $expect, '-mbl=0: comment in the first column' );

$output = tidy( $output, '-mbl=0' );
is( $output, $expect, '-mbl=0: second run' );

# With -kbl=2, the blank line is kept, so the comment is not moved
is( tidy( $source, '-mbl=0', '-kbl=2' ), $source, '-mbl=0 -kbl=2' );
