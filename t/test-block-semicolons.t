# Test the semicolon added at the end of a one-line block, with -sts and
# with -olbs=2.  A second run of perltidy, with the same options, used to
# format the output of the first run differently (cases 2 and 5 of git
# #231).  The first run must give the expected output, and a second run
# must not change it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'one-line block with -sts',
        params => [ '-sts', '-l=25' ],
        source => <<'EOS',
sub f {return 1}
sub g { return 1 }
if ($x) {print "y"}
sub foooooooooo { return 1 }
EOS
        expect => <<'EOS',
sub f { return 1 }
sub g { return 1 }
if ($x) { print "y" }

sub foooooooooo {
    return 1 ;
}
EOS
    },
    {
        name   => 'one-line block with -olbs=2',
        params => ['-olbs=2'],
        source => <<'EOS',
sub f {return 1}
sub g { return 1 }
EOS
        expect => <<'EOS',
sub f { return 1; }
sub g { return 1; }
EOS
    },
);

plan tests => 2 * @cases;

sub tidy {
    my ( $source, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$source,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return $output;
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my $first  = tidy( $case->{source}, @params );
    my $second = tidy( $first,          @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $first,          "$case->{name}: second run" );
}
