# Test a blank line deleted with -mbl=0 inside a list.  A second run of
# perltidy, with the same options, used to format the output of the first
# run differently (case 3 of git #231).  The first run must give the
# expected output, and a second run must not change it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'blank line in a list with -nanl -mbl=0',
        params => [ '-nanl', '-mbl=0' ],
        source => <<'EOS',
my $h = {
    a => 1,

    b => 2,
};
EOS
        expect => <<'EOS',
my $h = { a => 1, b => 2, };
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
