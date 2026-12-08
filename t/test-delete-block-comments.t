# Test block comments deleted with -dbc inside statements.  A second run
# of perltidy, with the same options, used to format the output of the
# first run differently (case 4 of git #231).  The first run must give the
# expected output, and a second run must not change it.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'comments inside statements with -dbc',
        params => ['-dbc'],
        source => <<'EOS',
++$_ for
#one space before eol:
values %_;
foo(
## a static comment
1,
    # an indented comment
2);
EOS
        expect => <<'EOS',
++$_ for values %_;
foo( 1, 2 );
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
