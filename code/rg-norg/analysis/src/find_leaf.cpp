#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
int find_leaf_cpp(DataFrame tree, DataFrame datum, int modelCol){
  int currentNodeID = 0;
  bool terminal = false;
  
  NumericVector nodeID = tree["nodeID"];
  NumericVector leftChild = tree["leftChild"];
  NumericVector rightChild = tree["rightChild"];
  NumericVector splitvarID = tree["splitvarID"];
  NumericVector splitval = tree["splitval"];
  LogicalVector terminalCol = tree["terminal"];
  StringVector prediction = tree["prediction"];
  while (!terminal){
    terminal = terminalCol(currentNodeID);
    if (!terminal){
      int columnIDX = splitvarID(currentNodeID);
      
      if (columnIDX >= modelCol){
        columnIDX += 1;
      }
      double testValue = datum[columnIDX];
      
      if (testValue > splitval(currentNodeID)){
        currentNodeID = rightChild(currentNodeID);
      } else{
        currentNodeID = leftChild(currentNodeID);
      }
    }
  }
  return(currentNodeID);
}


