# Test a hanging side comment after an opening block brace with -blao.  A
# second run of perltidy, with the same options, used to format the
# output of the first run differently (case 1 of git #231).  The first run
# must give the expected output, and a second run must not change it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'hanging side comment with -blao=1',
        params => ['-blao=1'],
        source => <<'EOS',
sub f { # a side comment
 # a hanging side comment
}
EOS
        expect => <<'EOS',
sub f {    # a side comment
           # a hanging side comment
}
EOS
    }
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
