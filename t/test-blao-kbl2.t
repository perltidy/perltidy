# Test --blank-lines-after-opening-block (-blao) with
# --keep-old-blank-lines=2 (-kbl=2): -blao asks for a minimum of blank
# lines, so a blank line which is already there must not be doubled, and
# a second run must not add blank lines again.  Also, an old blank line
# kept by -kbl=2 must not be counted as a new one, or it would cancel the
# blank line which perltidy adds after an =cut, as podchecker requires.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

plan tests => 5;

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
    return $output;
}

my $source = <<'EOS';
sub f {

    my $x = 1;
    return $x;
}
sub g {
    return 2;
}
EOS

my $expect = <<'EOS';
sub f {

    my $x = 1;
    return $x;
}

sub g {

    return 2;
}
EOS

foreach my $opts ( [qw( -blao=1 -kbl=1 )], [qw( -blao=1 -kbl=2 )] ) {
    my $output = run_perltidy( $source, @{$opts} );
    is( $output, $expect, "@{$opts}: one blank line after each '{'" );
    my $output2 = run_perltidy( $output, @{$opts} );
    is( $output2, $expect, "@{$opts}: a second run changes nothing" );
}

$source = <<'EOS';
my $x = 1;

=pod

Text

=cut
__END__
EOS

$expect = <<'EOS';
my $x = 1;

=pod

Text

=cut

__END__
EOS

is( run_perltidy( $source, '-kbl=2' ), $expect, '-kbl=2: blank after =cut' );
